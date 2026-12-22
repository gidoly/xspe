;;;; wii_lle_live_grand_milestone_batch270.lisp - Wii LLE Grand Milestone Batch 270:
;;;; Live Dual-CPU Starlet Mini-IOS Unified /dev/di + /dev/fs Server (9 IPC Rounds):
;;;;   - /dev/di (fd=5, Batches 266-267): DI_ReadDiscID + Encrypted DOL #1 (ps_add,
;;;;     sc #x1270) + Live Overwrite DOL #2 (ps_mul, sc #x2270) + icbi/isync + HW SHA-1.
;;;;   - /dev/fs (fd=4, Batches 268-269): 128B "SAV3" Multi-Page (NAND Pages 4+5)
;;;;     AES-128-CBC Encrypted Save Write/Read + 2-Block Raw HW SHA-1 Match.
;;;;   - Broadway lwarx/stwcx. Atomic Save-Generation Commit (0 -> 1) + GX Triangle
;;;;     + EFB->XFB + VI Display + verify = 600D0270h.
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

(defun stage-encrypted-disc-dol (img img-off plain-words key-words key-otp-base)
  (let ((pt-pa #x10008000)
        (ct-pa #x10008400)
        (nbytes (* (length plain-words) 4))
        (aes-blks (truncate (* (length plain-words) 4) 16))
        (off 0))
    ;; Stage raw big-endian PowerPC instruction bytes so HW AES decrypts executable BE code.
    (dolist (w plain-words)
      (sys.gc::gc-write32 (+ pt-pa off) w)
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
    ;; Copy encrypted bytes into virtual Wii disc image at img-off.
    (dotimes (i nbytes)
      (setf (aref img (+ img-off i)) (sys.gc::gc-read8 (+ ct-pa i))))))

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
;;;   00004000h: IPC mailbox & Broadway DOL / SC / PS / atomic save-gen results
;;;     +00h: reply_ptr      (LE, #x500)      +40h..+4Ch: PS inputs  (1.5f, 2.5f, 3.0f, 4.0f)
;;;     +04h: ipc_done       (LE, #x500)      +50h..+54h: DOL1 ps_add (4.5f, 6.5f)
;;;     +08h: round_count    (LE, #x500 -> 9) +58h: sc_arg1      (BE, saved -> 00001270h)
;;;     +10h: verify         (BE, 600D0270h)  +5Ch: sc_ret2      (BE, DOL2 -> 0D012270h)
;;;     +20h: di_sha1_h0     (LE, Starlet)    +60h..+64h: DOL2 ps_mul (4.5f, 10.0f)
;;;     +24h: dol1_sha1_h0   (LE, saved)      +68h: dol1_ran     (BE, D0110270h)
;;;     +28h: fs_wr_sha1_h0  (LE, Starlet)    +6Ch: dol2_ran     (BE, D0120270h)
;;;     +2Ch: fs_rd_sha1_h0  (LE, Starlet)    +70h: save_gen     (BE, 0 -> 1)
;;;     +30h: sc_cnt         (BE, #xC00 -> 2) +74h: save_gen_cr1 (BE, 20000000h)
;;;     +34h: sc_srr0        (BE, #xC00)      +78h: save_gen_cr2 (BE, 00000000h)
;;;     +38h: sc_arg         (BE, #xC00)
;;;     +3Ch: sc_ret1        (BE, DOL1 -> 0D011270h)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot       (B0070270h)      +4Ch: di_irq2
;;;     +04h: rst_post       (FFFFFFFFh)      +50h: di_aes_irq
;;;     +08h: ahbprot_pre    (00000000h)      +54h: fs_wr_aes_irq
;;;     +0Ch: ahbprot_post   (FFFFFFFFh)      +58h: fs_wr_nand_irq
;;;     +10h: open_count     (2)              +5Ch: fs_wr_sha_irq
;;;     +14h: ioctl_count    (3)              +60h: fs_rd_nand_irq
;;;     +18h: write_count    (1)              +64h: fs_rd_aes_irq
;;;     +1Ch: read_count     (1)              +68h: fs_rd_sha_irq
;;;     +20h: close_count    (2)              +6Ch..+7Ch: di_sha1_h0..h4 (DOL #2)
;;;     +24h: di_fd_open     (0)              +80h..+90h: fs_wr_sha1_h0..h4 (SAV3 write)
;;;     +28h: fs_fd_open     (0)              +94h..+A4h: fs_rd_sha1_h0..h4 (SAV3 read)
;;;     +2Ch: last_cmd       (2)
;;;     +30h: di_sr          (0000001Ah)
;;;     +34h: di_irq         (40000004h)
;;;     +38h: di_sha_irq     (40000008h)
;;;     +3Ch: di_in_off      (0)
;;;     +40h: di_in_len      (64)
;;;     +44h: di_out_ptr     (00006200h)
;;;     +48h: di_sr2         (0000001Ah)
;;;   00005100h: Broadway GX / PE / VI readback buffer (BE)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/di" (tag 44490001h, LE)
;;;   00006040h: Round 2 IOS_IOCTL fd=5, ioctl=70h DI_ReadDiscID (LE)
;;;   00006080h: Round 3 IOS_IOCTL fd=5, ioctl=71h DI_ReadEncryptedPartition (DOL #1)
;;;   000060C0h: Round 4 IOS_IOCTL fd=5, ioctl=71h DI_ReadEncryptedPartition (DOL #2)
;;;   00006100h: Round 5 IOS_CLOSE fd=5 (LE)
;;;   00006140h..61C0h: DI input descriptors (off=0/40h/80h, len=64)
;;;   00006200h: DI DMA output buffer (64B Wii disc header)
;;;   00006300h: Starlet DI DMA scratch buffer (64B encrypted Game DOL ciphertext)
;;;   00006500h: Round 6 IOS_OPEN  "/dev/fs" (tag 46530001h, LE)
;;;   00006540h: Round 7 IOS_WRITE fd=4, buf=6600h, len=128 (LE)
;;;   00006580h: Round 8 IOS_READ  fd=4, buf=6800h, len=128 (LE)
;;;   000065C0h: Round 9 IOS_CLOSE fd=4 (LE)
;;;   00006600h: Broadway 128B plaintext save payload ("SAV3", 32 words)
;;;   00006700h: Starlet FS encrypt scratch buffer (128B ciphertext -> NAND pages 4+5)
;;;   00006780h: Starlet FS NAND readback scratch buffer (128B ciphertext <- NAND pages 4+5)
;;;   00006800h: Broadway 128B decrypted readback buffer (32 words)
;;;   00020000h: Broadway decrypted Game DOL execution RAM (EA 80020000h)
;;;   00100000h: XFB framebuffer target in MEM1

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Build synthetic 512-byte Wii disc image:
;;   offset 00h..3Fh: 64B disc header ("RVL0" + magic 5D1C9EA3h)
;;   offset 40h..7Fh: 64B AES-128-CBC encrypted Game DOL #1 (ps_add, sc r4=1270h)
;;   offset 80h..BFh: 64B AES-128-CBC encrypted Game DOL #2 (ps_mul, sc r4=2270h)
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0))
      (hdr '(#x52564C30 #x30310000 #x00000000 #x00000270
             #x00000000 #x00000000 #x5D1C9EA3 #x00000000
             #x57494908 #x57494909 #x5749490A #x5749490B
             #x5749490C #x5749490D #x5749490E #x5749490F))
      (key '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
      (off 0))
  (dolist (w hdr)
    (setf (aref img off)       (logand (ash w -24) #xFF))
    (setf (aref img (+ off 1)) (logand (ash w -16) #xFF))
    (setf (aref img (+ off 2)) (logand (ash w -8) #xFF))
    (setf (aref img (+ off 3)) (logand w #xFF))
    (setq off (+ off 4)))
  ;; Game DOL #1 @ disc offset 40h -> decrypted to EA 80020000h:
  ;;   00: li r4, 0x1270             ; sc arg
  ;;   04: sc 0                      ; -> #xC00 returns r3 = 0D011270h
  ;;   08: stw r3, 0x3C(r5)          ; MEM1[403Ch] = sc_ret1
  ;;   0C: psq_l f4, 0(r16), 0, 0    ; (1.5f, 2.5f)
  ;;   10: psq_l f5, 8(r16), 0, 0    ; (3.0f, 4.0f)
  ;;   14: ps_add f6, f4, f5         ; (4.5f, 6.5f)
  ;;   18: psq_st f6, 16(r16), 0, 0  ; MEM1[4050h..4054h]
  ;;   1C: lis r9, 0xD011
  ;;   20: ori r9, r9, 0x0270
  ;;   24: stw r9, 0x68(r5)          ; dol1_ran = D0110270h
  ;;   28: blr
  ;;   2C..3C: "DOL1", 80020000h, 00000040h, 00001270h, CAFE0270h
  (stage-encrypted-disc-dol
   img
   #x40
   '(#x38801270 #x44000002 #x9065003C #xE0900000
     #xE0B00008 #x10C4282A #xF0D00010 #x3D20D011
     #x61290270 #x91250068 #x4E800020 #x444F4C31
     #x80020000 #x00000040 #x00001270 #xCAFE0270)
   key
   24)
  ;; Game DOL #2 @ disc offset 80h -> decrypted OVER EA 80020000h:
  ;;   00: li r4, 0x2270             ; sc arg
  ;;   04: sc 0                      ; -> #xC00 returns r3 = 0D012270h
  ;;   08: stw r3, 0x5C(r5)          ; MEM1[405Ch] = sc_ret2
  ;;   0C: psq_l f4, 0(r16), 0, 0    ; (1.5f, 2.5f)
  ;;   10: psq_l f5, 8(r16), 0, 0    ; (3.0f, 4.0f)
  ;;   14: ps_mul f6, f4, f5         ; (4.5f, 10.0f)
  ;;   18: psq_st f6, 32(r16), 0, 0  ; MEM1[4060h..4064h]
  ;;   1C: lis r9, 0xD012
  ;;   20: ori r9, r9, 0x0270
  ;;   24: stw r9, 0x6C(r5)          ; dol2_ran = D0120270h
  ;;   28: blr
  ;;   2C..3C: "DOL2", 80020000h, 00000040h, 00002270h, CAFE2270h
  (stage-encrypted-disc-dol
   img
   #x80
   '(#x38802270 #x44000002 #x9065005C #xE0900000
     #xE0B00008 #x10C40172 #xF0D00020 #x3D20D012
     #x61290270 #x9125006C #x4E800020 #x444F4C32
     #x80020000 #x00000040 #x00002270 #xCAFE2270)
   key
   24)
  (ref-host-file-put "batch270_disc.gcm" img)
  (setq *ref-host-args* '("batch270_disc.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Scrub staging RAM and AES/SHA state so Starlet must load OTP key, DMA disc/NAND, decrypt & hash live.
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x10008400 (ash i 2)) 0))
(dotimes (i 4)
  (sys.gc::hw-write32 #x2000C 0)
  (sys.gc::hw-write32 #x20010 0))
(dotimes (i 16)
  (setf (aref sys.gc::*hw-aes-cur-iv* i) 0))
(dotimes (i 5)
  (sys.gc::hw-write32 (+ #x30008 (ash i 2)) 0))

;; Clear MEM1 mailbox (4000h..407Ch), telemetry (5000h..50ACh), GX readback (5100h),
;; IPC/DI/FS buffers (6000h..68FCh), Game DOL RAM (20000h), and XFB target (100000h).
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 44)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 576)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed Paired-Singles inputs at MEM1[4040h..404Ch]: (1.5f, 2.5f) and (3.0f, 4.0f).
(sys.gc::gc-write32 #x00004040 #x3FC00000)
(sys.gc::gc-write32 #x00004044 #x40200000)
(sys.gc::gc-write32 #x00004048 #x40400000)
(sys.gc::gc-write32 #x0000404C #x40800000)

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

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0001BE) ; Reset -> main (700h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet unified mini-IOS /dev/di + /dev/fs IRQ handler @ SRAM 080h..6FCh (416 words).
(let ((irq-words
       '(
         #xE3A0A536 #xE3A07A05 #xE59A8000 #xE5981000 #xE587102C #xE3510001 #x0A000008 #xE3510006
         #x0A000020 #xE3510004 #x0A0000A0 #xE3510003 #x0A0000FE #xE3510002 #x0A00015C #xEA000175
         #xE598200C #xE59F35EC #xE1520003 #x0A000003 #xE59F35E4 #xE1520003 #x0A000009 #xEA00016D
         #xE3A02005 #xE5882008 #xE5882004 #xE3A02001 #xE5872024 #xE5972010 #xE2822001 #xE5872010
         #xEA000166 #xE3A02004 #xE5882008 #xE5882004 #xE3A02001 #xE5872028 #xE5972010 #xE2822001
         #xE5872010 #xEA00015D #xE5972024 #xE3520001 #x1A000158 #xE5982008 #xE3520005 #x1A000155
         #xE598200C #xE3520070 #x0A000002 #xE3520071 #x0A000021 #xEA00014F #xE5985010 #xE5954000
         #xE587403C #xE5986018 #xE5876044 #xE598301C #xE5873040 #xE59FB544 #xE3A0200A #xE58B2000
         #xE3A0232A #xE58B2008 #xE1A02124 #xE58B200C #xE58B3010 #xE58B6014 #xE58B3018 #xE3A02003
         #xE58B201C #xE59B2000 #xE5872030 #xE59A2038 #xE5872034 #xE3A0201A #xE58B2000 #xE3A02004
         #xE58A2038 #xE58A2030 #xE5883004 #xE5972014 #xE2822001 #xE5872014 #xEA000130 #xE5985010
         #xE5954000 #xE5986018 #xE598301C #xE3A09C63 #xE59FB4C8 #xE3A0200A #xE58B2000 #xE3A0232A
         #xE58B2008 #xE1A02124 #xE58B200C #xE58B3010 #xE58B9014 #xE58B3018 #xE3A02003 #xE58B201C
         #xE59B2000 #xE5872048 #xE59A2038 #xE587204C #xE3A0201A #xE58B2000 #xE3A02004 #xE58A2038
         #xE58A2030 #xE59FB478 #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001
         #xE352001C #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B9004
         #xE58B6008 #xE3A013F6 #xE58B1000 #xE59A1038 #xE5871050 #xE3A01004 #xE58A1038 #xE58A1030
         #xE59FC420 #xE59F1420 #xE58C1008 #xE59F141C #xE58C100C #xE59F1418 #xE58C1010 #xE59F1414
         #xE58C1014 #xE59F1410 #xE58C1018 #xE58C6004 #xE3A01103 #xE58C1000 #xE59A1038 #xE5871038
         #xE59F43F8 #xE59C1008 #xE5841000 #xE587106C #xE59C100C #xE5871070 #xE59C1010 #xE5871074
         #xE59C1014 #xE5871078 #xE59C1018 #xE587107C #xE3A01008 #xE58A1038 #xE58A1030 #xE5883004
         #xE5972014 #xE2822001 #xE5872014 #xEA0000DB #xE5972028 #xE3520001 #x1A0000D6 #xE5982008
         #xE3520004 #x1A0000D3 #xE598500C #xE5986010 #xE3560080 #x1A0000CF #xE3A0200E #xE58A2038
         #xE58A2030 #xE59FB358 #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001
         #xE352001C #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010 #xE3A09C67
         #xE58B5004 #xE58B9008 #xE3A0127D #xE58B1000 #xE59A1038 #xE5871054 #xE3A01004 #xE58A1038
         #xE58A1030 #xE59FC318 #xE3A01000 #xE58C1008 #xE3A01004 #xE58C100C #xE58C9010 #xE59F1304
         #xE58C1000 #xE59A1038 #xE5871058 #xE3A01002 #xE58A1038 #xE58A1030 #xE3A01005 #xE58C100C
         #xE2899040 #xE58C9010 #xE59F12D8 #xE58C1000 #xE3A01002 #xE58A1038 #xE58A1030 #xE59FC2A4
         #xE59F12A4 #xE58C1008 #xE59F12A0 #xE58C100C #xE59F129C #xE58C1010 #xE59F1298 #xE58C1014
         #xE59F1294 #xE58C1018 #xE58C5004 #xE3A01107 #xE58C1000 #xE59A1038 #xE587105C #xE59F4288
         #xE59C1008 #xE5841000 #xE5871080 #xE59C100C #xE5871084 #xE59C1010 #xE5871088 #xE59C1014
         #xE587108C #xE59C1018 #xE5871090 #xE3A01008 #xE58A1038 #xE58A1030 #xE3A02080 #xE5882004
         #xE5972018 #xE2822001 #xE5872018 #xEA00007B #xE5972028 #xE3520001 #x1A000076 #xE5982008
         #xE3520004 #x1A000073 #xE598500C #xE5986010 #xE3560080 #x1A00006F #xE3A0200E #xE58A2038
         #xE58A2030 #xE59FC1F8 #xE59F9200 #xE3A01000 #xE58C1008 #xE3A01004 #xE58C100C #xE58C9010
         #xE59F11EC #xE58C1000 #xE59A1038 #xE5871060 #xE3A01002 #xE58A1038 #xE58A1030 #xE3A01005
         #xE58C100C #xE2894040 #xE58C4010 #xE59F11C0 #xE58C1000 #xE3A01002 #xE58A1038 #xE58A1030
         #xE59FB17C #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001 #xE352001C
         #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B9004 #xE58B5008
         #xE59F1170 #xE58B1000 #xE59A1038 #xE5871064 #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC124
         #xE59F1124 #xE58C1008 #xE59F1120 #xE58C100C #xE59F111C #xE58C1010 #xE59F1118 #xE58C1014
         #xE59F1114 #xE58C1018 #xE58C5004 #xE3A01107 #xE58C1000 #xE59A1038 #xE5871068 #xE59F4118
         #xE59C1008 #xE5841000 #xE5871094 #xE59C100C #xE5871098 #xE59C1010 #xE587109C #xE59C1014
         #xE58710A0 #xE59C1018 #xE58710A4 #xE3A01008 #xE58A1038 #xE58A1030 #xE3A02080 #xE5882004
         #xE597201C #xE2822001 #xE587201C #xEA00001B #xE5982008 #xE3520005 #x0A000002 #xE3520004
         #x0A00000A #xEA000013 #xE5972024 #xE3520001 #x1A000010 #xE3A02000 #xE5872024 #xE5882004
         #xE5972020 #xE2822001 #xE5872020 #xEA00000B #xE5972028 #xE3520001 #x1A000006 #xE3A02000
         #xE5872028 #xE5882004 #xE5972020 #xE2822001 #xE5872020 #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x44490001 #x46530001
         #x0D006000 #x0D020000 #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0
         #x00004020 #x0D010000 #xC8800040 #x00004028 #x00006780 #xD0300040 #xD8000007 #x0000402C))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 700h..75Ch:
;;    Write ios_boot marker (B0070270h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070270))
      (off #x700))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway real-mode exception vectors (MSR[DR]=0, physical PA 00004000h).

;; 0x500 External interrupt handler (Hollywood IPC reply from Starlet).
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

;; 0xC00 System Call handler: record SRR0/r4 arg, return r3 = 0D010000h | r4 via rfi.
(write-ppc-words
 #x00000C00
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x30 14) (addi 15 15 1) (stw 15 #x30 14) ; sc_cnt++
    (mfspr 15 26) (stw 15 #x34 14)                   ; sc_srr0 = SRR0
    (stw 4 #x38 14)                                  ; sc_arg = r4
    (lis 3 #x0D01) (or 3 3 4)                        ; return 0D010000h | r4
    (rfi))
  #xC00))

;; 5. Broadway main at physical 00010000h (EA 80010000h).
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000) | MSR.FP (0x2000) and HID2.LSQE | HID2.PSE (0xA0000000)
          (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
          (lis 4 #xA000) (mtspr 920 4)
          ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (li 4 #x4000) (stw 4 4 3)
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)

          ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/di" 44490001h) @ 00006000h ===
          (lis 15 #x8000) (ori 15 15 #x6000)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4449) (ori 6 6 #x0001)
          (li 8 #x0C) (stwbrx 6 15 8)
          (lis 5 #x8000) (ori 5 5 #x4000)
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
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 5) (bne fail)
          (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 5) (bne fail)

          ;; === Round 2: IOS_IOCTL (cmd=6, fd=5, ioctl=70h DI_ReadDiscID) @ 00006040h ===
          (lis 16 #x8000) (ori 16 16 #x6040)
          (lis 18 #x8000) (ori 18 18 #x6140)
          (li 6 0) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 64) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 #x70) (li 8 #x0C) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6140)
          (li 8 #x10) (stwbrx 6 16 8)
          (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6200)
          (li 8 #x18) (stwbrx 6 16 8)
          (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6040)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r2
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r2)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 16 #x8000) (ori 16 16 #x6040)
          (lis 17 #x8000) (ori 17 17 #x6200)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          (lwz 7 #x00 17) (lis 9 #x5256) (ori 9 9 #x4C30) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 17) (cmpwi 7 #x0270) (bne fail)
          (lwz 7 #x18 17) (lis 9 #x5D1C) (ori 9 9 #x9EA3) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 17) (lis 9 #x5749) (ori 9 9 #x490F) (cmpw 7 9) (bne fail)

          ;; === Round 3: IOS_IOCTL 71h (DOL #1, off=40h, dst=00020000h) @ 00006080h ===
          (lis 16 #x8000) (ori 16 16 #x6080)
          (lis 18 #x8000) (ori 18 18 #x6180)
          (li 6 #x40) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 64) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 #x71) (li 8 #x0C) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6180)
          (li 8 #x10) (stwbrx 6 16 8)
          (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0002)
          (li 8 #x18) (stwbrx 6 16 8)
          (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6080)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r3
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r3)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 16 #x8000) (ori 16 16 #x6080)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          ;; Save & verify DOL #1 raw HW SHA-1 H0 == D24601C0h
          (li 8 #x20) (lwbrx 7 5 8)
          (li 8 #x24) (stwbrx 7 5 8)
          (lis 9 #xD246) (ori 9 9 #x01C0) (cmpw 7 9) (bne fail)

          ;; === Flush I-cache & execute decrypted Game DOL #1 @ 80020000h ===
          (lis 19 #x8002)
          (icbi 0 19)
          (isync)
          (lis 16 #x8000) (ori 16 16 #x4040)
          (mtctr 19)
          (bctrl)
          ;; Verify DOL #1: dol1_ran==D0110270h, sc_cnt==1, sc_arg==1270h, sc_ret1==0D011270h, ps_add==(4.5f, 6.5f)
          (lwz 7 #x68 5) (lis 9 #xD011) (ori 9 9 #x0270) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 5) (cmpwi 7 1) (bne fail)
          (lwz 7 #x38 5) (cmpwi 7 #x1270) (bne fail)
          (stw 7 #x58 5)
          (lwz 7 #x3C 5) (lis 9 #x0D01) (ori 9 9 #x1270) (cmpw 7 9) (bne fail)
          (lwz 7 #x50 5) (lis 9 #x4090) (cmpw 7 9) (bne fail)
          (lwz 7 #x54 5) (lis 9 #x40D0) (cmpw 7 9) (bne fail)

          ;; === Round 4: IOS_IOCTL 71h (DOL #2 overwrite, off=80h, dst=00020000h) @ 000060C0h ===
          ;; Reload HW_IPC base r3 (clobbered by DOL #1 SC #xC00 return value in r3).
          (lis 3 #xCD00)
          (lis 16 #x8000) (ori 16 16 #x60C0)
          (lis 18 #x8000) (ori 18 18 #x61C0)
          (li 6 #x80) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 64) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 #x71) (li 8 #x0C) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x61C0)
          (li 8 #x10) (stwbrx 6 16 8)
          (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0002)
          (li 8 #x18) (stwbrx 6 16 8)
          (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x60C0)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r4
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r4)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 16 #x8000) (ori 16 16 #x60C0)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          ;; Verify DOL #2 raw HW SHA-1 H0 == 2A6BAA61h
          (li 8 #x20) (lwbrx 7 5 8)
          (lis 9 #x2A6B) (ori 9 9 #xAA61) (cmpw 7 9) (bne fail)

          ;; === Flush I-cache & execute overwritten Game DOL #2 @ 80020000h ===
          (lis 19 #x8002)
          (icbi 0 19)
          (isync)
          (lis 16 #x8000) (ori 16 16 #x4040)
          (mtctr 19)
          (bctrl)
          ;; Verify DOL #2: dol2_ran==D0120270h, sc_cnt==2, sc_arg==2270h, sc_ret2==0D012270h, ps_mul==(4.5f, 10.0f)
          (lwz 7 #x6C 5) (lis 9 #xD012) (ori 9 9 #x0270) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 5) (cmpwi 7 2) (bne fail)
          (lwz 7 #x38 5) (cmpwi 7 #x2270) (bne fail)
          (lwz 7 #x5C 5) (lis 9 #x0D01) (ori 9 9 #x2270) (cmpw 7 9) (bne fail)
          (lwz 7 #x60 5) (lis 9 #x4090) (cmpw 7 9) (bne fail)
          (lwz 7 #x64 5) (lis 9 #x4120) (cmpw 7 9) (bne fail)

          ;; === Round 5: IOS_CLOSE /dev/di (cmd=2, fd=5) @ 00006100h ===
          (lis 3 #xCD00)
          (lis 18 #x8000) (ori 18 18 #x6100)
          (li 6 2) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 5) (li 8 #x08) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6100)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r5
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r5)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 18 #x8000) (ori 18 18 #x6100)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6100) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 5) (bne fail)
          (li 8 #x24) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Round 6: IOS_OPEN (cmd=1, tag="/dev/fs" 46530001h) @ 00006500h ===
          (lis 15 #x8000) (ori 15 15 #x6500)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4653) (ori 6 6 #x0001)
          (li 8 #x0C) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6500)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r6
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r6)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 15 #x8000) (ori 15 15 #x6500)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6500) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 4) (bne fail)
          (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 4) (bne fail)

          ;; === Round 7: IOS_WRITE (cmd=4, fd=4, buf=6600h, len=128) @ 00006540h ===
          ;; Write 128-byte "SAV3" multi-page save payload into MEM1[6600h..667Ch] (LE).
          (lis 17 #x8000) (ori 17 17 #x6600)
          (lis 6 #x5341) (ori 6 6 #x5633) (li 8 #x00) (stwbrx 6 17 8) ; "SAV3"
          (li 6 #x0002)                    (li 8 #x04) (stwbrx 6 17 8) ; 2 pages
          (li 6 #x0270)                    (li 8 #x08) (stwbrx 6 17 8) ; batch tag
          (li 6 #x0080)                    (li 8 #x0C) (stwbrx 6 17 8) ; len = 128
          (lis 6 #x5A5A) (ori 6 6 #x0004)
          (li 8 #x10)
          fill_loop
          (stwbrx 6 17 8)
          (addi 6 6 1)
          (addi 8 8 4)
          (cmpwi 8 128) (blt fill_loop)

          (lis 16 #x8000) (ori 16 16 #x6540)
          (li 6 4) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 4) (li 8 #x08) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6600)
          (li 8 #x0C) (stwbrx 6 16 8)
          (li 6 128) (li 8 #x10) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6540)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r7
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r7)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 16 #x8000) (ori 16 16 #x6540)
          (lis 17 #x8000) (ori 17 17 #x6600)
          (lis 19 #x8000) (ori 19 19 #x6700)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6540) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 128) (bne fail)
          (li 8 #x00) (lwbrx 7 17 8) (lwbrx 9 19 8) (cmpw 7 9) (beq fail)
          (li 8 #x40) (lwbrx 7 17 8) (lwbrx 9 19 8) (cmpw 7 9) (beq fail)
          ;; Verify SAV3 write raw HW SHA-1 H0 == A45DE6AFh
          (li 8 #x28) (lwbrx 7 5 8)
          (lis 9 #xA45D) (ori 9 9 #xE6AF) (cmpw 7 9) (bne fail)

          ;; === Round 8: IOS_READ (cmd=3, fd=4, buf=6800h, len=128) @ 00006580h ===
          (lis 18 #x8000) (ori 18 18 #x6580)
          (li 6 3) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 4) (li 8 #x08) (stwbrx 6 18 8)
          (lis 6 #x0000) (ori 6 6 #x6800)
          (li 8 #x0C) (stwbrx 6 18 8)
          (li 6 128) (li 8 #x10) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6580)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r8
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r8)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 17 #x8000) (ori 17 17 #x6600)
          (lis 18 #x8000) (ori 18 18 #x6580)
          (lis 20 #x8000) (ori 20 20 #x6800)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6580) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 128) (bne fail)
          (li 8 0)
          cmp_loop
          (lwbrx 7 17 8)
          (lwbrx 9 20 8)
          (cmpw 7 9) (bne fail)
          (addi 8 8 4)
          (cmpwi 8 128) (blt cmp_loop)
          (li 8 #x28) (lwbrx 7 5 8)
          (li 8 #x2C) (lwbrx 9 5 8)
          (cmpw 7 9) (bne fail)

          ;; === Round 9: IOS_CLOSE /dev/fs (cmd=2, fd=4) @ 000065C0h ===
          (lis 21 #x8000) (ori 21 21 #x65C0)
          (li 6 2) (li 8 #x00) (stwbrx 6 21 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 21 8)
          (li 6 4) (li 8 #x08) (stwbrx 6 21 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x65C0)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r9
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r9)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 21 #x8000) (ori 21 21 #x65C0)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x65C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 21 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 9) (bne fail)
          (li 8 #x24) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)
          (li 8 #x28) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Broadway lwarx/stwcx. Atomic Save-Generation Bump (0 -> 1) ===
          (addi 11 5 #x70)
          (lwarx 7 0 11)                   ; r7 = 0, set reservation
          (addi 7 7 1)                     ; r7 = 1
          (stwcx. 7 0 11)                  ; succeeds: CR0.EQ=1, mem=1
          (mfcr 15) (stw 15 #x74 5)        ; save_gen_cr1 = 20000000h
          (addi 7 7 1)                     ; r7 = 2
          (stwcx. 7 0 11)                  ; fails (no lwarx): CR0.EQ=0, mem stays 1
          (mfcr 16) (stw 16 #x78 5)        ; save_gen_cr2 = 00000000h
          (lwz 7 #x70 5) (cmpwi 7 1) (bne fail)
          (lwz 7 #x74 5) (lis 9 #x2000) (cmpw 7 9) (bne fail)
          (lwz 7 #x78 5) (cmpwi 7 0) (bne fail)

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
        ;; Emit PE_TOKEN (BP 48h = 0270h) and PE_FINISH (BP 45h = 0002h)
        (gx-bp-insns #x48 #x000270)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 11)  ; [5108h] = PE_SR (expect 000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 11)  ; [510Ch] = PE_TOKEN (expect 0270h)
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
          (lwz 7 #x0C 11) (cmpwi 7 #x0270) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x14 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (cmpwi 23 0) (beq fail)
          ;; Stamp pass verify = 600D0270h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0270)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0270)
          (stw 9 #x10 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Starlet init -> 9-round /dev/di + /dev/fs -> atomic commit -> GX/VI.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 131072 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "di-open-id: open ~D/~8,'0X fd ~D ioctl ~2,'0X disc ~8,'0X magic ~8,'0X tail ~8,'0X disr ~8,'0X irq ~8,'0X~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x0000604C)
        (sys.gc::gc-read32 #x00006200)
        (sys.gc::gc-read32 #x00006218)
        (sys.gc::gc-read32 #x0000623C)
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00005034))
(format t "di-dol1: res ~D sha0 ~8,'0X ran ~8,'0X sc-arg ~8,'0X sc-ret ~8,'0X ps-add ~8,'0X ~8,'0X~%"
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004024)
        (sys.gc::gc-read32 #x00004068)
        (sys.gc::gc-read32 #x00004058)
        (sys.gc::gc-read32 #x0000403C)
        (sys.gc::gc-read32 #x00004050)
        (sys.gc::gc-read32 #x00004054))
(format t "di-dol2: res ~D disr ~8,'0X irq ~8,'0X/~8,'0X/~8,'0X ran ~8,'0X sc-cnt ~D sc-arg ~8,'0X sc-ret ~8,'0X ps-mul ~8,'0X ~8,'0X~%"
        (mem1-read32-le #x000060C4)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00005038)
        (sys.gc::gc-read32 #x0000406C)
        (sys.gc::gc-read32 #x00004030)
        (sys.gc::gc-read32 #x00004038)
        (sys.gc::gc-read32 #x0000405C)
        (sys.gc::gc-read32 #x00004060)
        (sys.gc::gc-read32 #x00004064))
(format t "di-dol2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X close ~D fd-open ~D~%"
        (mem1-read32-le #x0000506C)
        (mem1-read32-le #x00005070)
        (mem1-read32-le #x00005074)
        (mem1-read32-le #x00005078)
        (mem1-read32-le #x0000507C)
        (mem1-read32-le #x00004020)
        (mem1-read32-le #x00006104)
        (mem1-read32-le #x00005024))
(format t "fs-write: open ~D/~8,'0X fd ~D len ~D irq ~8,'0X/~8,'0X/~8,'0X ct-diff ~D/~D~%"
        (mem1-read32-le #x00006500)
        (mem1-read32-le #x0000650C)
        (mem1-read32-le #x00006508)
        (mem1-read32-le #x00006544)
        (mem1-read32-le #x00005054)
        (mem1-read32-le #x00005058)
        (mem1-read32-le #x0000505C)
        (if (/= (mem1-read32-le #x00006700) (mem1-read32-le #x00006600)) 1 0)
        (if (/= (mem1-read32-le #x00006740) (mem1-read32-le #x00006640)) 1 0))
(format t "fs-wr-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005080)
        (mem1-read32-le #x00005084)
        (mem1-read32-le #x00005088)
        (mem1-read32-le #x0000508C)
        (mem1-read32-le #x00005090)
        (mem1-read32-le #x00004028))
(format t "fs-read: len ~D irq ~8,'0X/~8,'0X/~8,'0X match ~D payload ~8,'0X ~8,'0X ~8,'0X p5 ~8,'0X tail ~8,'0X~%"
        (mem1-read32-le #x00006584)
        (mem1-read32-le #x00005060)
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00005068)
        (let ((ok 1))
          (dotimes (i 32 ok)
            (when (/= (mem1-read32-le (+ #x00006600 (ash i 2)))
                      (mem1-read32-le (+ #x00006800 (ash i 2))))
              (setq ok 0))))
        (mem1-read32-le #x00006800)
        (mem1-read32-le #x00006804)
        (mem1-read32-le #x00006808)
        (mem1-read32-le #x00006840)
        (mem1-read32-le #x0000687C))
(format t "fs-rd-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X eq ~D close ~D fd-open ~D~%"
        (mem1-read32-le #x00005094)
        (mem1-read32-le #x00005098)
        (mem1-read32-le #x0000509C)
        (mem1-read32-le #x000050A0)
        (mem1-read32-le #x000050A4)
        (mem1-read32-le #x0000402C)
        (if (= (mem1-read32-le #x00004028) (mem1-read32-le #x0000402C)) 1 0)
        (mem1-read32-le #x000065C4)
        (mem1-read32-le #x00005028))
(format t "atomic-commit: gen ~D cr1 ~8,'0X cr2 ~8,'0X~%"
        (sys.gc::gc-read32 #x00004070)
        (sys.gc::gc-read32 #x00004074)
        (sys.gc::gc-read32 #x00004078))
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
(format t "grand-summary: rounds ~D open ~D ioctl ~D write ~D read ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x0000502C)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
