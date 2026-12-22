;;;; wii_lle_live_grand_milestone_batch260.lisp - Wii LLE Grand Milestone Batch 260:
;;;; Unified Live Dual-CPU Wii Retail Cold-Boot & Multi-Device Mini-IOS System LLE:
;;;;   1. Cold-Boot Chain-of-Trust (Batch 256):
;;;;        Boot0 ROM (FFFF0000h) -> boot1 SRAM (0D400400h) -> boot2 MEM2 (13F00000h)
;;;;        with live NAND DMA, HW AES-128-CBC decrypt, HW SHA-1 verification against
;;;;        OTP, Boot0 unmap (HW_BOOT0 = 00001000h), Broadway reset release via
;;;;        HW_RESETS BEFORE unlocking HW_AHBPROT = FFFFFFFFh.
;;;;   2. Unified Multi-Device Mini-IOS Resource Manager (Batches 257-259):
;;;;        Installed at Starlet SRAM 0D400800h (trampoline at 0D400080h), serving
;;;;        9 live IPC rounds across 3 IOS devices from Broadway:
;;;;          - /dev/es: OPEN (fd=3) + IOCTL 0Bh (OTP device ID + HW SHA-1) + CLOSE
;;;;          - /dev/fs: OPEN (fd=4) + IOCTLV 03h (NAND p2 + AES-128-CBC + SHA-1 -> DOL1) + CLOSE
;;;;          - /dev/di: OPEN (fd=5) + IOCTL 70h (DI_Read 0D006000h -> RVL0 + SHA-1) + CLOSE
;;;;   3. Live Broadway GX Triangle + EFB->XFB + VI Display Present (Batch 259):
;;;;        Verifies all Boot0/Boot1/Boot2 markers + digests + /dev/es + /dev/fs +
;;;;        /dev/di results & SHA-1 digests, renders a live GX colored triangle via
;;;;        WGP (CC008000h), copies EFB->XFB (MEM1 00100000h), emits PE_TOKEN=0260h
;;;;        and PE_FINISH, configures VI, verifies non-zero XFB pixels, and stamps
;;;;        verify = 600D0260h into MEM1[4010h].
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

(defun stage-encrypted-nand-image (page plain-words key-words sha-otp-base key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10008400)
        (nbytes (* (length plain-words) 4))
        (sha-blks (truncate (* (length plain-words) 4) 64))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    (dolist (w plain-words)
      (mem-write32-le (+ pt-pa off) w)
      (setq off (+ off 4)))
    (when (>= sha-otp-base 0)
      (sys.gc::hw-write32 #x30008 #x67452301)
      (sys.gc::hw-write32 #x3000C #xEFCDAB89)
      (sys.gc::hw-write32 #x30010 #x98BADCFE)
      (sys.gc::hw-write32 #x30014 #x10325476)
      (sys.gc::hw-write32 #x30018 #xC3D2E1F0)
      (sys.gc::hw-write32 #x30004 pt-pa)
      (sys.gc::hw-write32 #x30000 (logior #x80000000 (- sha-blks 1)))
      (dotimes (i 5)
        (starlet-set-otp-word (+ sha-otp-base i)
                              (sys.gc::hw-read32 (+ #x30008 (ash i 2))))))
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

;;; Cold-reset system & enable Starlet LLE IPC.
(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Mount synthetic 512-byte Wii disc image seeded with "RVL0" + magic 5D1C9EA3h.
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0))
      (hdr '(#x52564C30 #x30310000 #x00000000 #x00000260
#x00000000 #x00000000 #x5D1C9EA3 #x00000000
#x57494908 #x57494909 #x5749490A #x5749490B
#x5749490C #x5749490D #x5749490E #x5749490F))
      (off 0))
  (dolist (w hdr)
    (setf (aref img off)       (logand (ash w -24) #xFF))
    (setf (aref img (+ off 1)) (logand (ash w -16) #xFF))
    (setf (aref img (+ off 2)) (logand (ash w -8) #xFF))
    (setf (aref img (+ off 3)) (logand w #xFF))
    (setq off (+ off 4)))
  (ref-host-file-put "batch260_di.gcm" img)
  (setq *ref-host-args* '("batch260_di.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Clear MEM1 mailbox (4000h), boot telemetry (5000h), GX readback (5100h),
;; IOS telemetry (5200h), IPC/IO buffers (6000h..65FFh), and XFB (100000h).
(dotimes (i 16)  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 40)  (sys.gc::gc-write32 (+ #x00005200 (ash i 2)) 0))
(dotimes (i 384) (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 8)   (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed OTP slot 20 (device ID) for /dev/es ES_GetDeviceID.
(starlet-set-otp-word 20 #x12345260)

;; 1. Stage encrypted NAND images:
;;      page 0: boot1 (512B, OTP SHA 0..4, key 5..8)
;;      page 1: boot2 (256B, OTP SHA 9..13, key 14..17)
;;      page 2: /dev/fs "DOL1" payload (64B, OTP key 24..27)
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
     #xB0071260 #xD0300100 #xD800000F #x67452301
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
     #x0D800000 #x00005000 #xB0072260 #xFFFF0018
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000
     #x00000000 #x00000000 #x00000000 #x00000000))
      (fs-words
       '(
     #x444F4C31 #x80010000 #x00000040 #x00000260
     #xCAFE0004 #xCAFE0005 #xCAFE0006 #xCAFE0007
     #xCAFE0008 #xCAFE0009 #xCAFE000A #xCAFE000B
     #xCAFE000C #xCAFE000D #xCAFE000E #xCAFE000F)))
  (stage-encrypted-nand-image 0 boot1-words
                              '(#x00112233 #x44556677 #x8899AABB #xCCDDEEFF) 0 5)
  (stage-encrypted-nand-image 1 boot2-words
                              '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00) 9 14)
  (stage-encrypted-nand-image 2 fs-words
                              '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001) -1 24))

;; Scrub staging RAM, AES/SHA state, and IRQs so Boot0/Boot1/IOS must decrypt & verify live.
(dotimes (i 256)
  (mem-write32-le (+ #x10008000 (ash i 2)) 0)
  (mem-write32-le (+ #x10008400 (ash i 2)) 0)
  (mem-write32-le (+ #x13F00000 (ash i 2)) 0))
(dotimes (i 4)
  (sys.gc::hw-write32 #x2000C 0)
  (sys.gc::hw-write32 #x20010 0))
(dotimes (i 16)
  (setf (aref sys.gc::*hw-aes-cur-iv* i) 0))
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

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
     #x0D400400 #x00005000 #xB0070260 #xD0300200
     #xD800001F #x67452301 #xEFCDAB89 #x98BADCFE
     #x10325476 #xC3D2E1F0 #xC0000007))
      (off 0))
  (dolist (w boot0-words)
    (starlet-boot0-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet SRAM vector table (000h..01Ch), trampoline (080h..084h),
;;    and unified multi-device Mini-IOS IRQ handler (0800h..).
(starlet-sram-write32 #x000 #xEAFFFFFE) ; Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> trampoline (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .
(starlet-sram-write32 #x080 #xE51FF004) ; LDR PC, [PC, #-4]
(starlet-sram-write32 #x084 #x0D400800) ; -> unified Mini-IOS IRQ @ 0D400800h
(let ((irq-words
       '(
     #xE59FA4AC #xE59F74AC #xE59A8000 #xE5981000
     #xE5871010 #xE3510001 #x0A000006 #xE3510006
     #x0A000024 #xE3510007 #x0A0000A3 #xE3510002
     #x0A000101 #xEA000116 #xE598200C #xE59F3478
     #xE1520003 #x0A000006 #xE59F3470 #xE1520003
     #x0A000009 #xE59F3468 #xE1520003 #x0A00000C
     #xEA00010B #xE3A02003 #xE5882008 #xE5882004
     #xE3A02001 #xE5872014 #xEA00000A #xE3A02004
     #xE5882008 #xE5882004 #xE3A02001 #xE5872018
     #xEA000004 #xE3A02005 #xE5882008 #xE5882004
     #xE3A02001 #xE587201C #xE5972000 #xE2822001
     #xE5872000 #xEA0000F8 #xE5982008 #xE3520003
     #x0A000002 #xE3520005 #x0A000035 #xEA0000F0
     #xE5972014 #xE3520001 #x1A0000ED #xE598200C
     #xE352000B #x1A0000EA #xE59F23D8 #xE58A21EC
     #xE59A41F0 #xE5874020 #xE59F93CC #xE59F23CC
     #xE5892008 #xE59F23C8 #xE589200C #xE59F23C4
     #xE5892010 #xE59F23C0 #xE5892014 #xE59F23BC
     #xE5892018 #xE5982010 #xE5892004 #xE3A02102
     #xE5892000 #xE5985018 #xE59F63A4 #xE5992008
     #xE5852000 #xE5872050 #xE5862000 #xE599200C
     #xE5852004 #xE5872054 #xE5992010 #xE5852008
     #xE5872058 #xE5992014 #xE585200C #xE587205C
     #xE5992018 #xE5852010 #xE5872060 #xE5854014
     #xE3A02008 #xE58A2038 #xE58A2030 #xE3A02000
     #xE5882004 #xE5972004 #xE2822001 #xE5872004
     #xEA0000BD #xE597201C #xE3520001 #x1A0000B8
     #xE598200C #xE3520070 #x1A0000B5 #xE5985010
     #xE5954000 #xE5874044 #xE5986018 #xE587604C
     #xE598301C #xE5873048 #xE59FB308 #xE3A0200A
     #xE58B2000 #xE59F2300 #xE58B2008 #xE1A02124
     #xE58B200C #xE58B3010 #xE58B6014 #xE58B3018
     #xE3A02003 #xE58B201C #xE59B2000 #xE5872038
     #xE59A2038 #xE587203C #xE3A0201A #xE58B2000
     #xE3A02004 #xE58A2038 #xE58A2030 #xE59FC298
     #xE59F2298 #xE58C2008 #xE59F2294 #xE58C200C
     #xE59F2290 #xE58C2010 #xE59F228C #xE58C2014
     #xE59F2288 #xE58C2018 #xE58C6004 #xE3A02103
     #xE58C2000 #xE59A2038 #xE5872040 #xE59F427C
     #xE59C2008 #xE5842000 #xE5872078 #xE59C200C
     #xE587207C #xE59C2010 #xE5872080 #xE59C2014
     #xE5872084 #xE59C2018 #xE5872088 #xE3A02008
     #xE58A2038 #xE58A2030 #xE5883004 #xE5972004
     #xE2822001 #xE5872004 #xEA000077 #xE5972018
     #xE3520001 #x1A000072 #xE5982008 #xE3520004
     #x1A00006F #xE598200C #xE3520003 #x1A00006C
     #xE5982010 #xE3520001 #x1A000069 #xE5982014
     #xE3520001 #x1A000066 #xE5985018 #xE5954000
     #xE5956008 #xE5876034 #xE5940000 #xE587002C
     #xE5943004 #xE5873030 #xE3A0200E #xE58A2038
     #xE58A2030 #xE59FB1C8 #xE3A02018 #xE3821102
     #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001
     #xE352001C #xBAFFFFF8 #xE3A01000 #xE58B1010
     #xE58B1010 #xE58B1010 #xE58B1010 #xE59F9194
     #xE59F5194 #xE5891008 #xE589000C #xE5895010
     #xE59F1188 #xE5891000 #xE59A1038 #xE5871024
     #xE3A01002 #xE58A1038 #xE58A1030 #xE58B5004
     #xE58B6008 #xE59F1168 #xE58B1000 #xE59A1038
     #xE5871028 #xE3A01004 #xE58A1038 #xE58A1030
     #xE59FC114 #xE59F1114 #xE58C1008 #xE59F1110
     #xE58C100C #xE59F110C #xE58C1010 #xE59F1108
     #xE58C1014 #xE59F1104 #xE58C1018 #xE58C6004
     #xE3A01102 #xE58C1000 #xE59F4118 #xE59C1008
     #xE5841000 #xE5871064 #xE59C100C #xE5871068
     #xE59C1010 #xE587106C #xE59C1014 #xE5871070
     #xE59C1018 #xE5871074 #xE3A0100E #xE58A1038
     #xE58A1030 #xE3A02040 #xE5882004 #xE5972008
     #xE2822001 #xE5872008 #xEA000017 #xE5982008
     #xE3520003 #x0A000004 #xE3520004 #x0A000005
     #xE3520005 #x0A000006 #xEA00000D #xE3A02000
     #xE5872014 #xEA000004 #xE3A02000 #xE5872018
     #xEA000001 #xE3A02000 #xE587201C #xE3A02000
     #xE5882004 #xE597200C #xE2822001 #xE587200C
     #xEA000001 #xE3E02000 #xE5882004 #xE58A8008
     #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
     #xE25EF004 #x0D800000 #x00005200 #x45530001
     #x46530001 #x44490001 #x80000014 #x0D030000
     #x67452301 #xEFCDAB89 #x98BADCFE #x10325476
     #xC3D2E1F0 #x00004020 #x0D006000 #xA8000000
     #x00004028 #x0D020000 #x0D010000 #x00006300
     #xD0300040 #xD8000003 #x00004024))
      (off #x0800))
  (dolist (w irq-words)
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
          (lis 5 #x8000) (ori 5 5 #x4000)

          ;; Verify Boot0 -> Boot1 -> Boot2 chain-of-trust telemetry & SHA-1 H0s
          (lis 14 #x8000) (ori 14 14 #x5000)
          (li 8 #x00) (lwbrx 7 14 8) (lis 9 #xB007) (ori 9 9 #x0260) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 14 8) (cmpwi 7 1) (bne fail)
          (li 8 #x14) (lwbrx 7 14 8) (cmpwi 7 #x1000) (bne fail)
          (li 8 #x18) (lwbrx 7 14 8) (lis 9 #xB007) (ori 9 9 #x1260) (cmpw 7 9) (bne fail)
          (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 1) (bne fail)
          (li 8 #x2C) (lwbrx 7 14 8) (lis 9 #xB007) (ori 9 9 #x2260) (cmpw 7 9) (bne fail)
          (li 8 #x30) (lwbrx 7 14 8) (cmpwi 7 -1) (bne fail)
          (li 8 #x34) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)
          (li 8 #x38) (lwbrx 7 14 8) (cmpwi 7 -1) (bne fail)
          (li 8 #x3C) (lwbrx 7 14 8) (lis 9 #xEA00) (ori 9 9 #x0018) (cmpw 7 9) (bne fail)
          (li 8 #x40) (lwbrx 7 14 8) (lis 9 #x0684) (ori 9 9 #x19B6) (cmpw 7 9) (bne fail)
          (li 8 #x54) (lwbrx 7 14 8) (lis 9 #xE69E) (ori 9 9 #xBCCA) (cmpw 7 9) (bne fail)

          ;; ============ /dev/es: OPEN (fd=3) + IOCTL 0Bh + CLOSE ============
          (lis 15 #x8000) (ori 15 15 #x6000)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4553) (ori 6 6 #x0001) (li 8 #x0C) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_es1 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_es1)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6000)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)

          (lis 16 #x8000) (ori 16 16 #x6040)
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 #x0B) (li 8 #x0C) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6040) (li 8 #x10) (stwbrx 6 16 8)
          (li 6 64) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x60C0) (li 8 #x18) (stwbrx 6 16 8)
          (li 6 24) (li 8 #x1C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_es2 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_es2)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 16 #x8000) (ori 16 16 #x6040)
          (lis 17 #x8000) (ori 17 17 #x60C0)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
          (li 8 #x00) (lwbrx 7 17 8) (lis 9 #x6E1A) (ori 9 9 #x34B4) (cmpw 7 9) (bne fail)
          (li 8 #x14) (lwbrx 7 17 8) (lis 9 #x1234) (ori 9 9 #x5260) (cmpw 7 9) (bne fail)

          (lis 15 #x8000) (ori 15 15 #x6080)
          (li 6 2) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 3) (li 8 #x08) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_es3 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_es3)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6080)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (bne fail)

          ;; ============ /dev/fs: OPEN (fd=4) + IOCTLV 03h (NAND p2 + AES + SHA-1) + CLOSE ============
          (lis 15 #x8000) (ori 15 15 #x6100)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4653) (ori 6 6 #x0001) (li 8 #x0C) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6100) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_fs1 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_fs1)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6100)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 4) (bne fail)

          (lis 16 #x8000) (ori 16 16 #x6140)
          (lis 17 #x8000) (ori 17 17 #x6200)
          (lis 18 #x8000) (ori 18 18 #x6240)
          (li 6 2) (li 8 #x00) (stwbrx 6 18 8)       ; page = 2
          (li 6 4) (li 8 #x04) (stwbrx 6 18 8)       ; blocks = 4
          (lis 6 #x0000) (ori 6 6 #x6240) (li 8 #x00) (stwbrx 6 17 8)
          (li 6 8) (li 8 #x04) (stwbrx 6 17 8)
          (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x08) (stwbrx 6 17 8)
          (li 6 64) (li 8 #x0C) (stwbrx 6 17 8)
          (li 6 7) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 4) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 3) (li 8 #x0C) (stwbrx 6 16 8)
          (li 6 1) (li 8 #x10) (stwbrx 6 16 8)
          (li 6 1) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6200) (li 8 #x18) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6140) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_fs2 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_fs2)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 16 #x8000) (ori 16 16 #x6140)
          (lis 17 #x8000) (ori 17 17 #x6400)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          (li 8 #x00) (lwbrx 7 17 8) (lis 9 #x444F) (ori 9 9 #x4C31) (cmpw 7 9) (bne fail)
          (li 8 #x0C) (lwbrx 7 17 8) (cmpwi 7 #x0260) (bne fail)
          (li 8 #x3C) (lwbrx 7 17 8) (lis 9 #xCAFE) (ori 9 9 #x000F) (cmpw 7 9) (bne fail)
          (li 8 #x24) (lwbrx 7 5 8) (lis 9 #xED3F) (ori 9 9 #xFFD0) (cmpw 7 9) (bne fail)

          (lis 15 #x8000) (ori 15 15 #x6180)
          (li 6 2) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 4) (li 8 #x08) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6180) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_fs3 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_fs3)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6180)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (bne fail)

          ;; ============ /dev/di: OPEN (fd=5) + IOCTL 70h (DI_Read) + CLOSE ============
          (lis 15 #x8000) (ori 15 15 #x6480)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4449) (ori 6 6 #x0001) (li 8 #x0C) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6480) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_di1 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_di1)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x6480)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 5) (bne fail)

          (lis 16 #x8000) (ori 16 16 #x64C0)
          (lis 18 #x8000) (ori 18 18 #x6580)
          (li 6 0) (li 8 #x00) (stwbrx 6 18 8)       ; disc_off = 0
          (li 6 64) (li 8 #x04) (stwbrx 6 18 8)      ; len = 64
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 #x70) (li 8 #x0C) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6580) (li 8 #x10) (stwbrx 6 16 8)
          (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6500) (li 8 #x18) (stwbrx 6 16 8)
          (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x64C0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_di2 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_di2)
          (lis 3 #xCD00) (lis 5 #x8000) (ori 5 5 #x4000) (lis 16 #x8000) (ori 16 16 #x64C0)
          (lis 17 #x8000) (ori 17 17 #x6500)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          (lwz 7 #x00 17) (lis 9 #x5256) (ori 9 9 #x4C30) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 17) (cmpwi 7 #x0260) (bne fail)
          (lwz 7 #x18 17) (lis 9 #x5D1C) (ori 9 9 #x9EA3) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 17) (lis 9 #x5749) (ori 9 9 #x490F) (cmpw 7 9) (bne fail)
          (li 8 #x28) (lwbrx 7 5 8) (lis 9 #xAD28) (ori 9 9 #xC624) (cmpw 7 9) (bne fail)

          (lis 15 #x8000) (ori 15 15 #x65C0)
          (li 6 2) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x65C0) (stw 6 0 3) (li 6 #x11) (stw 6 4 3)
          w_di3 (li 8 #x04) (lwbrx 7 5 8) (cmpwi 7 0) (beq w_di3)
          (lis 5 #x8000) (ori 5 5 #x4000) (lis 15 #x8000) (ori 15 15 #x65C0)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 9) (bne fail)

          ;; ============ Live Broadway GX Triangle + EFB->XFB + VI Display ============
          (lis 11 #x8000) (ori 11 11 #x5100)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)
          (lis 4 #x0010) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x00 11)
          (lhz 7 #x02 22) (stw 7 #x04 11)
          (lis 3 #xCC00) (ori 3 3 #x3000) (li 4 -1) (stw 4 0 3)
          (lis 22 #xCC00) (ori 22 22 #x1000) (li 4 #x0003) (sth 4 #x0A 22)
          (lis 20 #x2080) (ori 20 20 #xE0FF)
          (lis 18 #xCC00) (ori 18 18 #x8000))
        (gx-xf-insns 0 #x3F800000)
        (gx-xf-insns 1 0) (gx-xf-insns 2 0) (gx-xf-insns 3 0)
        (gx-xf-insns 4 0) (gx-xf-insns 5 #x3F800000) (gx-xf-insns 6 0) (gx-xf-insns 7 0)
        (gx-xf-insns 8 0) (gx-xf-insns 9 0) (gx-xf-insns 10 #x3F800000) (gx-xf-insns 11 0)
        (gx-xf-insns #x1018 0)
        (gx-xf-insns #x1020 #x3F800000) (gx-xf-insns #x1021 0)
        (gx-xf-insns #x1022 #x3F800000) (gx-xf-insns #x1023 0)
        (gx-xf-insns #x1024 #x3F800000) (gx-xf-insns #x1025 0)
        (gx-xf-insns #x1026 1)
        (gx-xf-insns #x101A #x3F800000) (gx-xf-insns #x101B #x3F800000)
        (gx-xf-insns #x101C #x3F800000) (gx-xf-insns #x101D #x43AB0000)
        (gx-xf-insns #x101E #x43AB0000) (gx-xf-insns #x101F 0)
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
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
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        (gx-bp-insns #x48 #x000260)
        (gx-bp-insns #x45 #x000002)
        '((lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 11)
          (lhz 7 #x0E 22) (stw 7 #x0C 11)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600) (stw 7 #x20 11)
          (li 4 #x000F) (sth 4 #x0A 22)
          (lhz 7 #x0A 22) (stw 7 #x10 11)
          (lis 22 #xCC00) (lhz 7 #x00 22) (stw 7 #x1C 11)
          (lis 22 #xC800) (lwz 21 #x5014 22) (stw 21 #x14 11)
          (lis 22 #x8010) (lwz 23 0 22) (stw 23 #x18 11)
          (lwz 7 #x00 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 11) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 11) (cmpwi 7 #x0260) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x14 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (cmpwi 23 0) (beq fail)
          (lis 9 #x600D) (ori 9 9 #x0260)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0260)
          (stw 9 #x10 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Boot0 -> Boot1 -> Boot2 -> 9-round Mini-IOS -> GX/VI.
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
    (starlet-step-dual 65536 4)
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
    (format t "dev-es: fd ~D open-res ~D ioctl ~2,'0X res ~D otp ~8,'0X close-res ~D fd-open ~D sha1 ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem1-read32-le #x00006008)
            (mem1-read32-le #x00006004)
            (mem1-read32-le #x0000604C)
            (mem1-read32-le #x00006044)
            (mem1-read32-le #x000060D4)
            (mem1-read32-le #x00006084)
            (mem1-read32-le #x00005214)
            (mem1-read32-le #x00005250)
            (mem1-read32-le #x00005254)
            (mem1-read32-le #x00005258)
            (mem1-read32-le #x0000525C)
            (mem1-read32-le #x00005260))
    (format t "dev-fs: fd ~D open-res ~D ioctlv ~2,'0X page ~D blks ~D res ~D dol ~8,'0X ~8,'0X ~8,'0X ~8,'0X tail ~8,'0X close-res ~D fd-open ~D sha1 ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem1-read32-le #x00006108)
            (mem1-read32-le #x00006104)
            (mem1-read32-le #x0000614C)
            (mem1-read32-le #x0000522C)
            (mem1-read32-le #x00005230)
            (mem1-read32-le #x00006144)
            (mem1-read32-le #x00006400)
            (mem1-read32-le #x00006404)
            (mem1-read32-le #x00006408)
            (mem1-read32-le #x0000640C)
            (mem1-read32-le #x0000643C)
            (mem1-read32-le #x00006184)
            (mem1-read32-le #x00005218)
            (mem1-read32-le #x00005264)
            (mem1-read32-le #x00005268)
            (mem1-read32-le #x0000526C)
            (mem1-read32-le #x00005270)
            (mem1-read32-le #x00005274))
    (format t "dev-di: fd ~D open-res ~D ioctl ~2,'0X off ~D len ~D res ~D disr ~8,'0X disc ~8,'0X ~8,'0X ~8,'0X ~8,'0X magic ~8,'0X tail ~8,'0X close-res ~D fd-open ~D sha1 ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem1-read32-le #x00006488)
            (mem1-read32-le #x00006484)
            (mem1-read32-le #x000064CC)
            (mem1-read32-le #x00005244)
            (mem1-read32-le #x00005248)
            (mem1-read32-le #x000064C4)
            (mem1-read32-le #x00005238)
            (sys.gc::gc-read32 #x00006500)
            (sys.gc::gc-read32 #x00006504)
            (sys.gc::gc-read32 #x00006508)
            (sys.gc::gc-read32 #x0000650C)
            (sys.gc::gc-read32 #x00006518)
            (sys.gc::gc-read32 #x0000653C)
            (mem1-read32-le #x000065C4)
            (mem1-read32-le #x0000521C)
            (mem1-read32-le #x00005278)
            (mem1-read32-le #x0000527C)
            (mem1-read32-le #x00005280)
            (mem1-read32-le #x00005284)
            (mem1-read32-le #x00005288))
    (format t "gx-vi: cp ~8,'0X tfbl ~8,'0X dcr ~8,'0X xfb-addr ~8,'0X pe-set ~8,'0X token ~8,'0X pe-clr ~8,'0X pi-pe ~8,'0X efb ~8,'0X xfb ~8,'0X~%"
            (sys.gc::gc-read32 #x0000511C)
            (sys.gc::gc-read32 #x00005100)
            (sys.gc::gc-read32 #x00005104)
            (sys.gc::vi-xfb-address 0)
            (sys.gc::gc-read32 #x00005108)
            (sys.gc::gc-read32 #x0000510C)
            (sys.gc::gc-read32 #x00005110)
            (sys.gc::gc-read32 #x00005120)
            (sys.gc::gc-read32 #x00005114)
            (sys.gc::gc-read32 #x00005118))
    (format t "ipc-summary: rounds ~D open ~D ioctl ~D ioctlv ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem1-read32-le #x00004008)
            (mem1-read32-le #x00005200)
            (mem1-read32-le #x00005204)
            (mem1-read32-le #x00005208)
            (mem1-read32-le #x0000520C)
            (mem1-read32-le #x00005210)
            (sys.gc::gc-read32 #x00004010)
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
