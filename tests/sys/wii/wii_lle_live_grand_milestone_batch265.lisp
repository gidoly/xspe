;;;; wii_lle_live_grand_milestone_batch265.lisp - Wii LLE Grand Milestone Batch 265:
;;;; Unified End-to-End Dual-CPU Live Wii LLE (Unifying Batches 261-264):
;;;;   Phase 1 — Live Starlet IOS36 -> IOS58 Kernel Reload in MEM2 (13F00000h):
;;;;     - IOS36 boots in SRAM (380h), writes MEM1[3140h] = 00240001h (IOS36 v1),
;;;;       releases Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT (0 -> FFFFFFFFh).
;;;;     - Broadway verifies IOS36, opens /dev/es (fd=3), requests IOS_Reload(58) (ioctl=08h).
;;;;     - IOS36 loads OTP key (slots 24..27), DMAs 2048B encrypted IOS58 from NAND page 0
;;;;       into scratch 00007000h, decrypts via HW AES-128-CBC directly into MEM2[13F00000h],
;;;;       verifies HW SHA-1 (A6D002C1 3B127BDB 78D1832A 0C2E177A 0696D30C), patches SRAM indirect
;;;;       IRQ trampoline (0D400084h -> 13F00100h), updates MEM1[3140h] = 003A0001h (IOS58 v1),
;;;;       sends IOS_RELOAD_ACK (10580265h), and branches (BX) into live IOS58 in MEM2.
;;;;   Phase 2 — Live IOS58 Running in MEM2 Serving Multi-Device IPC + ES_LaunchTitle:
;;;;     - Round 3:  /dev/es        ES_GetVersion (ioctl=0Bh) -> 003A0001h
;;;;     - Rounds 4-6:  /dev/sdio/slot0 (fd=6) SDHC0 CMD17 block 0 + HW SHA-1
;;;;     - Rounds 7-9:  /dev/usb/oh0    (fd=7) OHCI0 HcRevision/HcControl/HcRhDescriptorA
;;;;     - Rounds 10-12: /dev/stm/immediate (fd=8) 93C56 SEEPROM + HW_GPIOB + HW_TIMER -> MEM1 & MEM2
;;;;     - Rounds 13-14: /dev/es ES_LaunchTitle (ioctl=08h) -> NAND page 1 -> HW AES-128-CBC ->
;;;;                     live big-endian PowerPC mini-DOL @ MEM1[00020000h] (EA 80020000h) + HW SHA-1
;;;;   Phase 3 — Live Broadway Decrypted DOL + SC + DEC + Hashed-PTE RO DSI + DSP ARAM/AI/SI/EXI:
;;;;     - Broadway waits for DEC (#x900), executes icbi/isync + bctrl into decrypted DOL @ 80020000h
;;;;       (live sc 0 #xC00 + Paired-Singles 4.5f/6.5f), verifies hashed-PTE RO DSI (#x300) recovery,
;;;;       runs 32B DSP ARAM DMA round-trip + AI/SI/EXI readbacks, stamps verify = 600D0265h.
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
        (ct-pa #x10009000)
        (nbytes (* (length plain-words) 4))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    (dolist (w plain-words)
      (mem2-write32-le (+ pt-pa off) w)
      (setq off (+ off 4)))
    (let ((slot key-otp-base))
      (dolist (k key-words)
        (starlet-set-otp-word slot k)
        (sys.gc::hw-write32 #x2000C k)
        (setq slot (+ slot 1))))
    (dotimes (i 4) (sys.gc::hw-write32 #x20010 0))
    (sys.gc::hw-write32 #x20004 pt-pa)
    (sys.gc::hw-write32 #x20008 ct-pa)
    (sys.gc::hw-write32 #x20000 (logior #x90000000 (- aes-blks 1)))
    (dotimes (i nbytes)
      (starlet-nand-poke8 page i (sys.gc::gc-read8 (+ ct-pa i))))))

(defun stage-encrypted-nand-ppc-payload (page plain-words key-words key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10009000)
        (nbytes (* (length plain-words) 4))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    (dolist (w plain-words)
      (sys.gc::gc-write32 (+ pt-pa off) w)
      (setq off (+ off 4)))
    (let ((slot key-otp-base))
      (dolist (k key-words)
        (starlet-set-otp-word slot k)
        (sys.gc::hw-write32 #x2000C k)
        (setq slot (+ slot 1))))
    (dotimes (i 4) (sys.gc::hw-write32 #x20010 0))
    (sys.gc::hw-write32 #x20004 pt-pa)
    (sys.gc::hw-write32 #x20008 ct-pa)
    (sys.gc::hw-write32 #x20000 (logior #x90000000 (- aes-blks 1)))
    (dotimes (i nbytes)
      (starlet-nand-poke8 page i (sys.gc::gc-read8 (+ ct-pa i))))))

(defun pte-addr (sdr1 vsid ea hbit)
  (let* ((htaborg (logand sdr1 #xFFFF0000))
         (htabmask (ldb (byte 9 0) sdr1))
         (page-idx (ldb (byte 16 12) ea))
         (h1 (logxor (logand vsid #x7FFFF) page-idx))
         (h (if (= hbit 1) (logand (lognot h1) #x7FFFF) h1))
         (mid9 (logand (ldb (byte 9 10) h) htabmask))
         (lo10 (logand h #x3FF)))
    (logior htaborg (ash mid9 16) (ash lo10 6))))

(defun install-pte (sdr1 vsid ea hbit pa pp)
  (let* ((pte (pte-addr sdr1 vsid ea hbit))
         (api (ldb (byte 6 22) ea))
         (w0 (logior #x80000000 (ash (logand vsid #xFFFFFF) 7) (ash (logand hbit 1) 6) api))
         (w1 (logior (logand pa #xFFFFF000) (logand pp 3))))
    (sys.gc::gc-write32 pte w0)
    (sys.gc::gc-write32 (+ pte 4) w1)
    pte))

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed synthetic 512-byte SD block 0 (offset 0) with 128 big-endian words (53443000h + i).
(dotimes (i 128)
  (let ((w (+ #x53443000 i))
        (off (ash i 2)))
    (starlet-sdhc-poke8 0 off       (logand (ash w -24) #xFF))
    (starlet-sdhc-poke8 0 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-sdhc-poke8 0 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-sdhc-poke8 0 (+ off 3) (logand w #xFF))))

;; Seed synthetic 93C56 SEEPROM words 0 & 1.
(starlet-set-seeprom-word 0 #x5345)
(starlet-set-seeprom-word 1 #x0265)

;; Clear OS globals, mailbox, telemetry, readback/ARAM, IPC/SD/OHCI/STM/scratch, DOL, HTAB, MEM2.
(sys.gc::gc-write32 #x00003140 0)
(sys.gc::gc-write32 #x00003180 0)
(sys.gc::gc-write32 #x00003184 0)
(dotimes (i 48) (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 48) (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16) (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 32) (sys.gc::gc-write32 (+ #x00005200 (ash i 2)) 0))
(dotimes (i 320) (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 512) (sys.gc::gc-write32 (+ #x00007000 (ash i 2)) 0))
(dotimes (i 16) (sys.gc::gc-write32 (+ #x00020000 (ash i 2)) 0))
(dotimes (i 16384) (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))
(dotimes (i 512) (mem2-write32-le (+ #x13F00000 (ash i 2)) 0))

;; Seed Paired-Singles inputs at MEM1[4040h..404Ch]: (1.5f, 2.5f) and (3.0f, 4.0f).
(sys.gc::gc-write32 #x00004040 #x3FC00000)
(sys.gc::gc-write32 #x00004044 #x40200000)
(sys.gc::gc-write32 #x00004048 #x40400000)
(sys.gc::gc-write32 #x0000404C #x40800000)

;; Seed 32-byte DSP ARAM DMA source pattern at PA 00005200h (BE).
(write-ppc-words
 #x00005200
 '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00
   #xCAFEBABE #x01234567 #x89ABCDEF #xA5A50265))

;; Seed RO hashed-PTE target page and install RO (PP=3) primary PTE (EA 50002000h -> PA 00042000h).
(sys.gc::gc-write32 #x00042000 #xBA730265)
(install-pte #x00100000 #x000105 #x50002000 0 #x00042000 3)

;; 1. Stage AES-128-CBC encrypted 2048-byte IOS58 ARMv5TE kernel in NAND page 0 (OTP slots 24..27).
;;    Python-verified raw SHA-1: A6D002C1 3B127BDB 78D1832A 0C2E177A 0696D30C
(let ((ios58-words
       '(
         #xE59FA024 #xE59F7024 #xE59F1024 #xE5871004 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #x1058B007 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #xE59FA500 #xE59F7500 #xE59A8000 #xE5981000 #xE587103C #xE3510001 #x0A000004 #xE3510006
         #x0A000020 #xE3510002 #x0A000125 #xEA00012D #xE598200C #xE59F34D4 #xE1520003 #x03A02003
         #x0A00000F #xE598200C #xE59F34C4 #xE1520003 #x03A02006 #x0A00000A #xE598200C #xE59F34B4
         #xE1520003 #x03A02007 #x0A000005 #xE598200C #xE59F34A4 #xE1520003 #x03A02008 #x0A000000
         #xEA000118 #xE5882008 #xE5882004 #xE5972038 #xE2822001 #xE5872038 #xE5972014 #xE2822001
         #xE5872014 #xEA000111 #xE5982008 #xE3520003 #x0A000006 #xE3520006 #x0A000070 #xE3520007
         #x0A0000B2 #xE3520008 #x0A0000C1 #xEA000105 #xE598200C #xE352000B #x0A000002 #xE3520008
         #x0A000009 #xEA0000FF #xE5986018 #xE59F142C #xE5861000 #xE3A02000 #xE5882004 #xE597201C
         #xE2822001 #xE587201C #xEA0000F8 #xE5984010 #xE5940000 #xE5870074 #xE59F3404 #xE1500003
         #x1A0000F0 #xE5943004 #xE5873078 #xE59F53F4 #xE1530005 #x1A0000EB #xE5986018 #xE3A0200E
         #xE58A2038 #xE58A2030 #xE59FB3DC #xE3A0201C #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C
         #xE2822001 #xE3520020 #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010
         #xE59F93A8 #xE59F53A8 #xE3A01000 #xE5891008 #xE3A01001 #xE589100C #xE5895010 #xE59F1394
         #xE5891000 #xE59A1038 #xE587106C #xE3A01002 #xE58A1038 #xE58A1030 #xE59F437C #xE58B5004
         #xE58B4008 #xE59F1374 #xE58B1000 #xE59A1038 #xE5871070 #xE3A01004 #xE58A1038 #xE58A1030
         #xE59FC35C #xE59F135C #xE58C1008 #xE59F1358 #xE58C100C #xE59F1354 #xE58C1010 #xE59F1350
         #xE58C1014 #xE59F134C #xE58C1018 #xE58C4004 #xE3A01103 #xE58C1000 #xE59C1008 #xE58710A0
         #xE59C100C #xE58710A4 #xE59C1010 #xE58710A8 #xE59C1014 #xE58710AC #xE59C1018 #xE58710B0
         #xE3A01008 #xE58A1038 #xE58A1030 #xE59F9308 #xE59F12CC #xE5891040 #xE59F12C8 #xE5891044
         #xE59F12F8 #xE5861000 #xE3A02000 #xE5882004 #xE597201C #xE2822001 #xE587201C #xEA00009B
         #xE598200C #xE3520007 #x1A000096 #xE5986018 #xE598301C #xE59F42C8 #xE5942040 #xE5872060
         #xE59F22C0 #xE584202C #xE594202C #xE5872064 #xE3A02003 #xE5842034 #xE5842038 #xE5846000
         #xE59F22A4 #xE5842004 #xE3A02000 #xE5842008 #xE59F2298 #xE584200C #xE5942000 #xE5872068
         #xE5942030 #xE5872054 #xE59A2038 #xE5872058 #xE3A02003 #xE5842030 #xE3A02080 #xE58A2038
         #xE58A2030 #xE59FC238 #xE59F2238 #xE58C2008 #xE59F2234 #xE58C200C #xE59F2230 #xE58C2010
         #xE59F222C #xE58C2014 #xE59F2228 #xE58C2018 #xE58C6004 #xE3A024C0 #xE58C2000 #xE59A2038
         #xE587205C #xE59C2008 #xE5872080 #xE59C200C #xE5872084 #xE59C2010 #xE5872088 #xE59C2014
         #xE587208C #xE59C2018 #xE5872090 #xE3A02008 #xE58A2038 #xE58A2030 #xE3A02040 #xE5882004
         #xE597201C #xE2822001 #xE587201C #xEA000057 #xE598200C #xE3520001 #x1A000052 #xE5986018
         #xE59F41CC #xE5942000 #xE5862000 #xE5942004 #xE5862004 #xE5942048 #xE5862008 #xE3A02000
         #xE5882004 #xE597201C #xE2822001 #xE587201C #xEA000046 #xE598200C #xE59F3198 #xE1520003
         #x1A000040 #xE598C018 #xE59F618C #xE3A02B07 #xE58A20E4 #xE3A04000 #xE3A09000 #xE58A90E0
         #xE3842C03 #xE3A0300A #xE3A09B01 #xE3120C02 #x13899A01 #xE58A90E0 #xE3899B02 #xE58A90E0
         #xE3C99B02 #xE58A90E0 #xE1A02082 #xE2533001 #x1AFFFFF4 #xE3A05000 #xE3A03010 #xE3A09B03
         #xE58A90E0 #xE59AB0E8 #xE1A05085 #xE31B0A02 #x13855001 #xE3A09B01 #xE58A90E0 #xE2533001
         #x1AFFFFF5 #xE3A09000 #xE58A90E0 #xE78C5104 #xE7865104 #xE2844001 #xE3540002 #xBAFFFFDD
         #xE3A02020 #xE58A20C4 #xE58A20C0 #xE59A20C8 #xE58C2008 #xE5862008 #xE59F20E0 #xE58A2010
         #xE59A2010 #xE58C200C #xE586200C #xE3A02000 #xE5882004 #xE597201C #xE2822001 #xE587201C
         #xEA00000A #xE5972038 #xE2522001 #xE5872038 #xE3A02000 #xE5882004 #xE5972020 #xE2822001
         #xE5872020 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101
         #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x45530001 #x53443030 #x4F483030 #x53544D30
         #x003A0001 #x00010001 #x48414B45 #x0D020000 #x0D010000 #x00007000 #xD0300040 #x00020000
         #xD8000003 #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #x00003140
         #x80020000 #x0D070000 #x000E0101 #x00010200 #x11200011 #x0D050000 #x00006001 #x10008000
         #x00001234 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000 #x00000000
         )))
  (stage-encrypted-nand-arm-image
   0 ios58-words '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F002) 24))

;; 2. Stage AES-128-CBC encrypted 64-byte PowerPC mini-DOL in NAND page 1 (OTP slots 28..31).
;;    Reuses exact B263 mini-DOL; Python-verified raw SHA-1: A5EB5453 CDF52939 6E414784 DB682B9D DE7C7BFC
(stage-encrypted-nand-ppc-payload
 1
 '(#x38600263 #x44000002 #x9065003C #xE0900000
   #xE0B00008 #x10C4282A #xF0D00010 #x3D20D01B
   #x61290263 #x91250028 #x4E800020 #x444F4C31
   #x80020000 #x00000040 #x00000263 #xCAFE0263)
 '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001)
 28)

;; Scrub staging RAM and AES/SHA state so Starlet must load OTP keys, DMA NAND, decrypt & hash live.
(dotimes (i 512)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10009000 (ash i 2)) 0))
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

;; 3. Install Starlet SRAM vector table (000h..01Ch) and indirect IRQ trampoline (080h..084h).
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

;; 4. Install IOS36 IRQ handler @ SRAM 100h..378h.
(let ((irq-words
       '(
         #xE59FA218 #xE59F7218 #xE59A8000 #xE5981000 #xE3510001 #x0A000002 #xE3510006 #x0A00000D
         #xEA000076 #xE598200C #xE59F31F8 #xE1520003 #x1A000072 #xE3A02003 #xE5882008 #xE5882004
         #xE3A02001 #xE5872038 #xE5972014 #xE2822001 #xE5872014 #xEA00006B #xE5972038 #xE3520001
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
         #x0D800000 #x00005000 #x45530001 #x0D020000 #x0D010000 #x00007000 #xD0300800 #x13F00000
         #xD800007F #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #xC000001F
         #x00004020 #xA6D002C1 #x0D400084 #x13F00100 #x00003140 #x003A0001 #x10580265
         ))
      (off #x100))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Install IOS36 main @ SRAM 380h..3F0h:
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

;; 6. Broadway real-mode exception vectors (MSR[DR]=0, physical PA 00004000h):
;; 0x300 DSI handler
(write-ppc-words
 #x00000300
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x60 14) (addi 15 15 1) (stw 15 #x60 14)
    (mfspr 15 19) (stw 15 #x64 14)
    (mfspr 15 18) (stw 15 #x68 14)
    (mfspr 15 27) (stw 15 #x6C 14)
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)
    (rfi))
  #x300))

;; 0x500 External interrupt handler (Hollywood IPC reply from Starlet)
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)
    (lis 12 #x0000) (ori 12 12 #x4000)
    (li 8 #x00) (stwbrx 11 12 8)
    (li 8 #x08) (lwbrx 9 12 8)
    (addi 9 9 1)
    (stwbrx 9 12 8)
    (li 9 1)
    (li 8 #x04) (stwbrx 9 12 8)
    (li 9 #x14)
    (stw 9 #x04 10)
    (lis 9 #x4000)
    (stw 9 #x30 10)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)
    (rfi))
  #x500))

;; 0x900 Decrementer handler (uses only r14/r15)
(write-ppc-words
 #x00000900
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x80 14) (addi 15 15 1) (stw 15 #x80 14)
    (mfspr 15 26) (stw 15 #x84 14)
    (mfspr 15 27) (stw 15 #x88 14)
    (lis 15 #x7FFF) (ori 15 15 #xFFFF)
    (mtspr 22 15)
    (rfi))
  #x900))

;; 0xC00 System Call handler (uses only r14/r15/r3)
(write-ppc-words
 #x00000C00
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x30 14) (addi 15 15 1) (stw 15 #x30 14)
    (mfspr 15 26) (stw 15 #x34 14)
    (stw 3 #x38 14)
    (lis 3 #x0D01) (ori 3 3 #x0263)
    (rfi))
  #xC00))

;; 7. Broadway main at physical 00010000h (EA 80010000h).
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
  '(;; Arm short DEC countdown (40h), enable MSR.EE | MSR.FP, and HID2.LSQE | HID2.PSE
    (li 4 #x40) (mtspr 22 4)
    (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
    (lis 4 #xA000) (mtspr 920 4)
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
    (stw 7 #x24 5)
    (lis 9 #x0024) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)

    ;; === R1: IOS_OPEN "/dev/es" (fd=3) @ 6000h ===
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x4553) (ori 6 6 #x0001) (li 8 #x0C) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r1 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r1)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6000)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)

    ;; === R2: IOS_IOCTL fd=3 ioctl=08h IOS_Reload(58) @ 6020h (in=6180h) ===
    (lis 16 #x8000) (ori 16 16 #x6020)
    (lis 17 #x8000) (ori 17 17 #x6180)
    (li 6 58) (li 8 #x00) (stwbrx 6 17 8)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x0C) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6180) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x14) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6020) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r2 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r2)
    (lis 14 #x8000) (ori 14 14 #x5000)
    wait_ios58 (li 8 #x04) (lwbrx 7 14 8) (cmpwi 7 0) (beq wait_ios58)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 16 #x8000) (ori 16 16 #x6020) (lis 18 #x8000) (ori 18 18 #x3140)
    (li 8 #x00) (lwbrx 7 5 8) (stw 7 #x90 5)
    (lis 9 #x1058) (ori 9 9 #x0265) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 18 8) (stw 7 #x2C 5)
    (lis 9 #x003A) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 14 8) (lis 9 #x1058) (ori 9 9 #xB007) (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 5 8) (lis 9 #xA6D0) (ori 9 9 #x02C1) (cmpw 7 9) (bne fail)

    ;; === R3: IOS_IOCTL fd=3 ioctl=0Bh ES_GetVersion @ 6040h (out=6190h) ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 11) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6190) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r3 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r3)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 17 #x8000) (ori 17 17 #x6190)
    (li 8 #x00) (lwbrx 7 17 8) (stw 7 #x94 5)
    (lis 9 #x003A) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)

    ;; === R4: IOS_OPEN "/dev/sdio/slot0" (fd=6) @ 6060h ===
    (lis 15 #x8000) (ori 15 15 #x6060)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x5344) (ori 6 6 #x3030) (li 8 #x0C) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6060) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r4 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r4)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6060)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 6) (bne fail)

    ;; === R5: IOS_IOCTL fd=6 ioctl=07h SDIO_ReadBlock @ 6080h (out=6200h, 64) ===
    (lis 16 #x8000) (ori 16 16 #x6080)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 6) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 7) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6200) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r5 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r5)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 16 #x8000) (ori 16 16 #x6080)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
    (lis 17 #x8000) (ori 17 17 #x6200)
    (lwz 7 #x00 17) (lis 9 #x5344) (ori 9 9 #x3000) (cmpw 7 9) (bne fail)

    ;; === R6: IOS_CLOSE fd=6 @ 60A0h ===
    (lis 16 #x8000) (ori 16 16 #x60A0)
    (li 6 2) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 6) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x60A0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r6 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r6)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000)

    ;; === R7: IOS_OPEN "/dev/usb/oh0" (fd=7) @ 60C0h ===
    (lis 15 #x8000) (ori 15 15 #x60C0)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x4F48) (ori 6 6 #x3030) (li 8 #x0C) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r7 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r7)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x60C0)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 7) (bne fail)

    ;; === R8: IOS_IOCTL fd=7 ioctl=01h OHCI0 @ 60E0h (out=6480h) ===
    (lis 16 #x8000) (ori 16 16 #x60E0)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 7) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 1) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 12) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x60E0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r8 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r8)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 17 #x8000) (ori 17 17 #x6480)
    (li 8 #x00) (lwbrx 7 17 8) (cmpwi 7 #x10) (bne fail)
    (li 8 #x08) (lwbrx 7 17 8) (cmpwi 7 #x02) (bne fail)

    ;; === R9: IOS_CLOSE fd=7 @ 6100h ===
    (lis 16 #x8000) (ori 16 16 #x6100)
    (li 6 2) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 7) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6100) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r9 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r9)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000)

    ;; === R10: IOS_OPEN "/dev/stm/immediate" (fd=8) @ 6120h ===
    (lis 15 #x8000) (ori 15 15 #x6120)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x5354) (ori 6 6 #x4D30) (li 8 #x0C) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6120) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r10 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r10)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6120)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 8) (bne fail)

    ;; === R11: IOS_IOCTL fd=8 ioctl=6001h STM_GetState @ 6140h (out=6490h & MEM2 10008000h) ===
    (lis 16 #x8000) (ori 16 16 #x6140)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 #x6001) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6490) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 16) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6140) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r11 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r11)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 17 #x8000) (ori 17 17 #x6490)
    (li 8 #x00) (lwbrx 7 17 8) (cmpwi 7 #x5345) (bne fail)
    (li 8 #x04) (lwbrx 7 17 8) (cmpwi 7 #x0265) (bne fail)
    (li 8 #x08) (lwbrx 7 17 8) (cmpwi 7 #x0020) (bne fail)
    (li 8 #x0C) (lwbrx 7 17 8) (cmpwi 7 #x1234) (bne fail)
    (lis 17 #x9000) (ori 17 17 #x8000)
    (li 8 #x00) (lwbrx 7 17 8) (cmpwi 7 #x5345) (bne fail)
    (li 8 #x0C) (lwbrx 7 17 8) (cmpwi 7 #x1234) (bne fail)

    ;; === R12: IOS_CLOSE fd=8 @ 6160h ===
    (lis 16 #x8000) (ori 16 16 #x6160)
    (li 6 2) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6160) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r12 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r12)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000)

    ;; === R13: IOS_IOCTL fd=3 ioctl=08h ES_LaunchTitle @ 61A0h (in=61C0h, out=61D0h) ===
    (lis 16 #x8000) (ori 16 16 #x61A0)
    (lis 17 #x8000) (ori 17 17 #x61C0)
    (lis 6 #x0001) (ori 6 6 #x0001) (li 8 #x00) (stwbrx 6 17 8)
    (lis 6 #x4841) (ori 6 6 #x4B45) (li 8 #x04) (stwbrx 6 17 8)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x0C) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x61C0) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x61D0) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x1C) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x61A0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r13 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r13)
    (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 17 #x8000) (ori 17 17 #x61D0)
    (li 8 #x00) (lwbrx 7 17 8) (lis 9 #x8002) (cmpw 7 9) (bne fail)

    ;; === R14: IOS_CLOSE fd=3 @ 61E0h ===
    (lis 16 #x8000) (ori 16 16 #x61E0)
    (li 6 2) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x61E0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
    wait_r14 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq wait_r14)
    (lis 5 #x8000) (ori 5 5 #x4000) (lis 14 #x8000) (ori 14 14 #x5000)
    (li 8 #x38) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

    ;; === Ensure DEC (#x900) fired ===
    wait_dec (lwz 7 #x80 5) (cmpwi 7 0) (beq wait_dec)

    ;; === Flush I-cache & jump into freshly decrypted DOL @ 80020000h ===
    (lis 19 #x8002) (icbi 0 19) (isync)
    (lis 16 #x8000) (ori 16 16 #x4040)
    (mtctr 19) (bctrl)
    (lwz 7 #x28 5) (lis 9 #xD01B) (ori 9 9 #x0263) (cmpw 7 9) (bne fail)
    (lwz 7 #x30 5) (cmpwi 7 1) (bne fail)
    (lwz 7 #x38 5) (cmpwi 7 #x0263) (bne fail)
    (lwz 7 #x3C 5) (lis 9 #x0D01) (ori 9 9 #x0263) (cmpw 7 9) (bne fail)
    (lwz 7 #x50 5) (lis 9 #x4090) (cmpw 7 9) (bne fail)
    (lwz 7 #x54 5) (lis 9 #x40D0) (cmpw 7 9) (bne fail)

    ;; === Hashed-PTE RO (PP=3) + Live DSI (#x300) Fault Recovery ===
    (lis 4 #x0010) (mtspr 25 4)
    (li 4 #x0105) (mtsr 5 4)
    (lis 4 #x5000) (ori 4 4 #x2000)
    (lwz 7 0 4) (stw 7 #x70 5)
    (lis 6 #xBAD0) (ori 6 6 #x0265) (stw 6 0 4)
    (lis 4 #x8004) (ori 4 4 #x2000)
    (lwz 7 0 4) (stw 7 #x74 5)
    (lwz 7 #x60 5) (cmpwi 7 1) (bne fail)
    (lwz 7 #x64 5) (lis 9 #x5000) (ori 9 9 #x2000) (cmpw 7 9) (bne fail)
    (lwz 7 #x68 5) (lis 9 #x0A00) (cmpw 7 9) (bne fail)
    (lis 9 #xBA73) (ori 9 9 #x0265)
    (lwz 7 #x70 5) (cmpw 7 9) (bne fail)
    (lwz 7 #x74 5) (cmpw 7 9) (bne fail)

    ;; === Live Broadway DSP ARAM DMA (32B) + AI + SI + EXI Verification ===
    (lis 11 #x8000) (ori 11 11 #x5100)
    (lis 12 #xCC00) (ori 12 12 #x5000)
    (li 4 #x0063) (sth 4 #x12 12)
    (li 4 #x0123) (sth 4 #x1A 12)
    (lhz 6 #x12 12) (lhz 7 #x16 12) (slwi 6 6 16) (or 6 6 7) (stw 6 #x00 11)
    (lhz 7 #x1A 12) (stw 7 #x04 11)
    (li 4 0) (sth 4 #x20 12) (li 4 #x5200) (sth 4 #x22 12)
    (li 4 0) (sth 4 #x24 12) (sth 4 #x26 12) (sth 4 #x28 12) (li 4 #x0020) (sth 4 #x2A 12)
    (li 4 0) (sth 4 #x20 12) (li 4 #x5240) (sth 4 #x22 12)
    (li 4 0) (sth 4 #x24 12) (sth 4 #x26 12) (li 4 0) (ori 4 4 #x8000) (sth 4 #x28 12)
    (li 4 #x0020) (sth 4 #x2A 12)
    (lis 12 #xCC00) (ori 12 12 #x6C00)
    (li 4 #x0052) (stw 4 #x00 12) (lwz 7 #x00 12) (stw 7 #x08 11)
    (li 4 0) (ori 4 4 #xAB12) (stw 4 #x04 12) (lwz 7 #x04 12) (stw 7 #x0C 11)
    (li 4 #x1234) (stw 4 #x0C 12) (lwz 7 #x0C 12) (stw 7 #x10 11)
    (lis 12 #xCC00) (ori 12 12 #x6400)
    (lis 4 #x00F7) (ori 4 4 #x0200) (stw 4 #x30 12) (lwz 7 #x30 12) (stw 7 #x14 11)
    (lis 4 #x1234) (ori 4 4 #x5678) (stw 4 #x3C 12) (lwz 7 #x3C 12) (stw 7 #x18 11)
    (lis 12 #xCC00) (ori 12 12 #x6800)
    (li 4 #x0040) (stw 4 #x00 12) (lwz 7 #x00 12) (stw 7 #x1C 11)
    (li 4 #x2000) (stw 4 #x04 12) (lwz 7 #x04 12) (stw 7 #x20 11)
    (li 4 #x0080) (stw 4 #x08 12) (lwz 7 #x08 12) (stw 7 #x24 11)
    (li 4 #x0020) (stw 4 #x14 12) (lwz 7 #x14 12) (stw 7 #x28 11)
    (li 4 #x3000) (stw 4 #x18 12) (lwz 7 #x18 12) (stw 7 #x2C 11)
    (lis 12 #x8000) (ori 12 12 #x5200)
    (lwz 7 #x40 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)
    (lwz 7 #x5C 12) (lis 9 #xA5A5) (ori 9 9 #x0265) (cmpw 7 9) (bne fail)

    ;; Stamp grand milestone pass verify = 600D0265h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0265) (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0265) (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 8. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 65536 4)

(format t "ios36-boot: marker ~8,'0X ios ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (sys.gc::gc-read32 #x00004024)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010))
(format t "ios58-handoff: ios ~8,'0X->~8,'0X boot ~8,'0X tramp ~8,'0X ack ~8,'0X esver ~8,'0X~%"
        (sys.gc::gc-read32 #x00004024)
        (sys.gc::gc-read32 #x0000402C)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x00004090)
        (sys.gc::gc-read32 #x00004094))
(format t "ios58-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "sdio-ohci: sd ~8,'0X caps ~8,'0X clk ~8,'0X sha0 ~8,'0X ohci ~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00006200)
        (mem1-read32-le #x00005060)
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00005080)
        (mem1-read32-le #x00006480)
        (mem1-read32-le #x00006484)
        (mem1-read32-le #x00006488))
(format t "stm-mem1-mem2: m1 ~4,'0X:~4,'0X:~8,'0X:~8,'0X m2 ~4,'0X:~4,'0X:~8,'0X:~8,'0X~%"
        (mem1-read32-le #x00006490)
        (mem1-read32-le #x00006494)
        (mem1-read32-le #x00006498)
        (mem1-read32-le #x0000649C)
        (mem1-read32-le #x10008000)
        (mem1-read32-le #x10008004)
        (mem1-read32-le #x10008008)
        (mem1-read32-le #x1000800C))
(format t "es-dol: tid ~8,'0X_~8,'0X entry ~8,'0X sha0 ~8,'0X ran ~8,'0X sc ~D/~8,'0X->~8,'0X ps ~8,'0X:~8,'0X~%"
        (mem1-read32-le #x00003180)
        (mem1-read32-le #x00003184)
        (mem1-read32-le #x000061D0)
        (mem1-read32-le #x000050A0)
        (sys.gc::gc-read32 #x00004028)
        (sys.gc::gc-read32 #x00004030)
        (sys.gc::gc-read32 #x00004038)
        (sys.gc::gc-read32 #x0000403C)
        (sys.gc::gc-read32 #x00004050)
        (sys.gc::gc-read32 #x00004054))
(format t "dec-mmu: dec ~D srr1 ~8,'0X ro ~8,'0X dsi ~D dar ~8,'0X dsisr ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x00004080)
        (sys.gc::gc-read32 #x00004088)
        (sys.gc::gc-read32 #x00004070)
        (sys.gc::gc-read32 #x00004060)
        (sys.gc::gc-read32 #x00004064)
        (sys.gc::gc-read32 #x00004068)
        (sys.gc::gc-read32 #x00004074))
(format t "aram-dma: ~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005240)
        (sys.gc::gc-read32 #x00005244)
        (sys.gc::gc-read32 #x00005248)
        (sys.gc::gc-read32 #x0000524C)
        (sys.gc::gc-read32 #x00005250)
        (sys.gc::gc-read32 #x00005254)
        (sys.gc::gc-read32 #x00005258)
        (sys.gc::gc-read32 #x0000525C))
(format t "dsp-ai-si-exi: ar ~8,'0X ref ~8,'0X ai ~8,'0X:~8,'0X:~8,'0X si ~8,'0X:~8,'0X exi0 ~8,'0X:~8,'0X:~8,'0X exi1 ~8,'0X:~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118)
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120)
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x0000512C))
(format t "grand-summary: rounds ~D open ~D reload ~D ioctl ~D close ~D fd-open ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00005038)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
