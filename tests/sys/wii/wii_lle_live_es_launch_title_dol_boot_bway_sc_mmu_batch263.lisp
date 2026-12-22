;;;; wii_lle_live_es_launch_title_dol_boot_bway_sc_mmu_batch263.lisp - Wii LLE Batch 263:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/es ES_LaunchTitle (NAND -> AES-128-CBC -> SHA-1)
;;;; + Broadway Decrypted DOL Boot @ 80020000h + Live SC (#xC00) + Paired-Singles
;;;; + Hashed-PTE RO DSI (#x300) Fault Recovery.
;;;;
;;;;   3-round IOS-style /dev/es launch flow running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h
;;;;                -> Starlet assigns fd=3, writes result=3, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=08h ES_LaunchTitle,
;;;;                in_ptr=00006140h [title_id = 00010001_48414B45h],
;;;;                out_ptr=00006200h [4B entry EA]) @ 00006040h
;;;;                -> Starlet loads OTP title key (slots 24..27), DMAs 64B encrypted
;;;;                   mini-DOL (16 big-endian PowerPC instructions!) from NAND page 0
;;;;                   into scratch 00006300h, decrypts via HW AES-128-CBC (0D020000h)
;;;;                   directly into Broadway target RAM MEM1[00020000h] (EA 80020000h),
;;;;                   verifies HW SHA-1 (0D030000h) storing H0 into MEM1[4020h] and
;;;;                   H0..H4 into MEM1[5040h..5050h], writes Wii MEM1 OS globals
;;;;                   (3140h = IOS58 003A0001h, 3180h = title_id hi, 3184h = title_id lo),
;;;;                   W1C clears NAND/AES/SHA IRQs, writes entry EA 80020000h to out_ptr,
;;;;                   sets result=0, and replies 00006040h via Y1.
;;;;     - Broadway verifies Round 2 reply, entry EA 80020000h, IOS58/title_id globals,
;;;;       and SHA-1 H0, executes icbi + isync on 80020000h, and branches via mtctr/bctrl
;;;;       directly into the freshly decrypted PowerPC DOL at 80020000h!
;;;;     - The decrypted DOL executes a live PowerPC sc (#xC00 handler increments sc_cnt
;;;;       and returns r3 = 0D010263h), performs a live Paired-Singles check
;;;;       (1.5f,2.5f)+(3.0f,4.0f)=(4.5f,6.5f), stamps dol_ran = D01B0263h into MEM1[4028h],
;;;;       and returns via blr.
;;;;     - Broadway executes a live Hashed-PTE RO (PP=3) store at EA 50002000h -> PA 00042000h,
;;;;       recovering from live DSI (#x300, DAR=50002000h, DSISR=0A000000h) with PA intact.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h
;;;;                -> Starlet closes fd=3, clears fd_open=0, sets result=0, replies 00006080h.
;;;;     - Broadway stamps verify = 600D0263h (BE) into MEM1[4010h].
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

(defun stage-encrypted-nand-ppc-payload (page plain-words key-words key-otp-base)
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
    ;; Poke encrypted bytes into NAND page.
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00003140h: Wii OS global IOS version (LE from Starlet STR: 003A0001h = IOS58)
;;;   00003180h: Wii OS global title_id high (LE: 00010001h)
;;;   00003184h: Wii OS global title_id low  (LE: 48414B45h "HAKE")
;;;   00004000h: IPC mailbox & Broadway DOL/SC/PS/DSI results
;;;     +00h: reply_ptr    (LE, #x500)      +38h: sc_arg       (BE, #xC00 -> 00000263h)
;;;     +04h: ipc_done     (LE, #x500)      +3Ch: sc_ret       (BE, DOL  -> 0D010263h)
;;;     +08h: round_count  (LE, #x500)      +40h: ps_in_a0     (BE, 1.5f = 3FC00000h)
;;;     +10h: verify       (BE, 600D0263h)  +44h: ps_in_a1     (BE, 2.5f = 40200000h)
;;;     +20h: sha1_h0      (LE, Starlet)    +48h: ps_in_b0     (BE, 3.0f = 40400000h)
;;;     +28h: dol_ran      (BE, D01B0263h)  +4Ch: ps_in_b1     (BE, 4.0f = 40800000h)
;;;     +30h: sc_cnt       (BE, #xC00)      +50h: ps_out_0     (BE, 4.5f = 40900000h)
;;;     +34h: sc_srr0      (BE, #xC00)      +54h: ps_out_1     (BE, 6.5f = 40D00000h)
;;;     +60h: dsi_cnt      (BE, #x300)      +6Ch: dsi_srr1     (BE, #x300)
;;;     +64h: dsi_dar      (BE, #x300)      +70h: pte_ro_read  (BE, BA730263h)
;;;     +68h: dsi_dsisr    (BE, #x300)      +74h: ro_after     (BE, BA730263h)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070263h)      +24h: nand_irq
;;;     +04h: rst_post     (FFFFFFFFh)      +28h: aes_irq
;;;     +08h: ahbprot_pre  (00000000h)      +2Ch: tid_hi
;;;     +0Ch: ahbprot_post (FFFFFFFFh)      +30h: tid_lo
;;;     +10h: open_count   (1)              +34h: out_ptr
;;;     +14h: ioctl_count  (1)              +40h..+50h: sha1_h0..h4
;;;     +18h: close_count  (1)
;;;     +1Ch: fd_open      (0)
;;;     +20h: last_cmd     (2)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/es" (tag 45530001h, LE)
;;;   00006040h: Round 2 IOS_IOCTL fd=3, ioctl=08h ES_LaunchTitle (LE)
;;;   00006080h: Round 3 IOS_CLOSE fd=3 (LE)
;;;   00006140h: in_ptr  (title_id_hi=00010001h, title_id_lo=48414B45h, LE)
;;;   00006200h: out_ptr (entry EA = 80020000h, LE)
;;;   00006300h: Starlet NAND DMA scratch buffer (64B ciphertext)
;;;   00020000h: Broadway decrypted mini-DOL execution RAM (EA 80020000h)
;;;   00042000h: Hashed-PTE RO target page (seeded BA730263h)
;;;   00100000h: 64 KiB Hashed Page Table (SDR1 = 00100000h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear OS globals, mailbox, telemetry, IPC buffers, target DOL RAM, and 64 KiB HTAB.
(sys.gc::gc-write32 #x00003140 0)
(sys.gc::gc-write32 #x00003180 0)
(sys.gc::gc-write32 #x00003184 0)
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00020000 (ash i 2)) 0))
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed Paired-Singles inputs at MEM1[4040h..404Ch]: (1.5f, 2.5f) and (3.0f, 4.0f).
(sys.gc::gc-write32 #x00004040 #x3FC00000)
(sys.gc::gc-write32 #x00004044 #x40200000)
(sys.gc::gc-write32 #x00004048 #x40400000)
(sys.gc::gc-write32 #x0000404C #x40800000)

;; Seed RO hashed-PTE target page and install RO (PP=3) primary PTE (EA 50002000h -> PA 00042000h).
(sys.gc::gc-write32 #x00042000 #xBA730263)
(install-pte #x00100000 #x000105 #x50002000 0 #x00042000 3)

;; Stage AES-128-CBC encrypted 64-byte mini-DOL (16 big-endian PowerPC instructions) in NAND page 0.
;;   00: li r3, 0x0263
;;   04: sc 0                      (-> #xC00 returns r3 = 0D010263h)
;;   08: stw r3, 0x3C(r5)          (save sc_ret into MEM1[403Ch])
;;   0C: psq_l f4, 0(r16), 0, 0    (load 1.5f, 2.5f)
;;   10: psq_l f5, 8(r16), 0, 0    (load 3.0f, 4.0f)
;;   14: ps_add f6, f4, f5         (4.5f, 6.5f)
;;   18: psq_st f6, 16(r16), 0, 0  (store to MEM1[4050h..4054h])
;;   1C: lis r9, 0xD01B
;;   20: ori r9, r9, 0x0263
;;   24: stw r9, 0x28(r5)          (dol_ran = D01B0263h)
;;   28: blr                       (return to caller)
;;   2C..3C: "DOL1", 80020000h, 00000040h, 00000263h, CAFE0263h
(stage-encrypted-nand-ppc-payload
 0
 '(#x38600263 #x44000002 #x9065003C #xE0900000
   #xE0B00008 #x10C4282A #xF0D00010 #x3D20D01B
   #x61290263 #x91250028 #x4E800020 #x444F4C31
   #x80020000 #x00000040 #x00000263 #xCAFE0263)
 '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001)
 24)

;; Scrub staging RAM and AES/SHA state so Starlet must load OTP key, DMA NAND, decrypt & hash live.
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

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000DE) ; Reset -> main (380h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet straight-line mini-IOS /dev/es IRQ handler @ SRAM 080h..32Ch (no BL).
;;    Handles cmd=1 (IOS_OPEN "/dev/es" -> fd=3),
;;            cmd=6 (IOS_IOCTL ES_LaunchTitle ioctl=08h: NAND DMA -> HW AES-128-CBC ->
;;                   MEM1[00020000h] -> HW SHA-1 -> OS globals 3140h/3180h/3184h -> entry 80020000h),
;;            cmd=2 (IOS_CLOSE fd=3).
(let ((irq-words
       '(#xE59FA254 #xE59F7254 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000F #xE3510002 #x0A000076 #xEA000082 #xE598200C #xE59F3228 #xE1520003 #x1A00007E
         #xE3A02003 #xE5882008 #xE5882004 #xE3A02001 #xE587201C #xE5972010 #xE2822001 #xE5872010
         #xEA000077 #xE597201C #xE3520001 #x1A000072 #xE5982008 #xE3520003 #x1A00006F #xE598200C
         #xE3520008 #x1A00006C #xE5984010 #xE5940000 #xE587002C #xE59F31CC #xE1500003 #x1A000066
         #xE5943004 #xE5873030 #xE59F51BC #xE1530005 #x1A000061 #xE5986018 #xE5876034 #xE3A0200E
         #xE58A2038 #xE58A2030 #xE59FB1A0 #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0 #xE58B100C
         #xE2822001 #xE352001C #xBAFFFFF8 #xE3A01000 #xE58B1010 #xE58B1010 #xE58B1010 #xE58B1010
         #xE59F916C #xE59F516C #xE5891008 #xE589100C #xE5895010 #xE59F1160 #xE5891000 #xE59A1038
         #xE5871024 #xE3A01002 #xE58A1038 #xE58A1030 #xE59F4148 #xE58B5004 #xE58B4008 #xE59F1144
         #xE58B1000 #xE59A1038 #xE5871028 #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC12C #xE59F112C
         #xE58C1008 #xE59F1128 #xE58C100C #xE59F1124 #xE58C1010 #xE59F1120 #xE58C1014 #xE59F111C
         #xE58C1018 #xE58C4004 #xE3A01103 #xE58C1000 #xE59F910C #xE59C1008 #xE5891000 #xE5871040
         #xE59C100C #xE5871044 #xE59C1010 #xE5871048 #xE59C1014 #xE587104C #xE59C1018 #xE5871050
         #xE3A0100E #xE58A1038 #xE58A1030 #xE59F90D4 #xE59F10D4 #xE5891000 #xE59F1088 #xE5891040
         #xE59F1084 #xE5891044 #xE59F1094 #xE5861000 #xE3A02000 #xE5882004 #xE5972014 #xE2822001
         #xE5872014 #xEA00000E #xE597201C #xE3520001 #x1A000009 #xE5982008 #xE3520003 #x1A000006
         #xE3A02000 #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA000001 #xE3E02000
         #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000
         #x00005000 #x45530001 #x00010001 #x48414B45 #x0D020000 #x0D010000 #x00006300 #xD0300040
         #x00020000 #x80020000 #xD8000003 #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476
         #xC3D2E1F0 #x00004020 #x00003140 #x003A0001))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh:
;;    Write ios_boot marker (B0070263h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070263))
      (off #x380))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway real-mode exception vectors (MSR[DR]=0, physical PA 00004000h):

;; 0x300 DSI handler: record DAR/DSISR/SRR1, advance SRR0 += 4 to skip faulting store.
(write-ppc-words
 #x00000300
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x60 14) (addi 15 15 1) (stw 15 #x60 14) ; dsi_cnt++
    (mfspr 15 19) (stw 15 #x64 14)                   ; dsi_dar = DAR
    (mfspr 15 18) (stw 15 #x68 14)                   ; dsi_dsisr = DSISR
    (mfspr 15 27) (stw 15 #x6C 14)                   ; dsi_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x300))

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

;; 0xC00 System Call handler: record SRR0/arg, return r3 = 0D010263h via rfi.
(write-ppc-words
 #x00000C00
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x30 14) (addi 15 15 1) (stw 15 #x30 14) ; sc_cnt++
    (mfspr 15 26) (stw 15 #x34 14)                   ; sc_srr0 = SRR0
    (stw 3 #x38 14)                                  ; sc_arg = r3
    (lis 3 #x0D01) (ori 3 3 #x0263)                  ; return 0D010263h
    (rfi))
  #xC00))

;; 5. Broadway main at physical 00010000h (EA 80010000h).
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
  '(;; Enable MSR.EE (0x8000) | MSR.FP (0x2000) and HID2.LSQE | HID2.PSE (0xA0000000)
    (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
    (lis 4 #xA000) (mtspr 920 4)
    ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
    (lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)
    (li 4 #x4000) (stw 4 4 3)
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)

    ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h ===
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x4553) (ori 6 6 #x0001)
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
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)
    (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)

    ;; === Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=08h ES_LaunchTitle) @ 00006040h ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (lis 17 #x8000) (ori 17 17 #x6140)
    ;; in_ptr @ 00006140h: title_id = 00010001_48414B45h (LE words)
    (lis 6 #x0001) (ori 6 6 #x0001) (li 8 #x00) (stwbrx 6 17 8)
    (lis 6 #x4841) (ori 6 6 #x4B45) (li 8 #x04) (stwbrx 6 17 8)
    ;; Build IOS_IOCTL command struct @ 00006040h
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x0C) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6140) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 8) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6200) (li 8 #x18) (stwbrx 6 16 8)
    (li 6 4) (li 8 #x1C) (stwbrx 6 16 8)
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
    ;; Verify Round 2 reply, result==0, entry EA==80020000h, OS globals, SHA-1 H0
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (lis 9 #x8002) (cmpw 7 9) (bne fail)
    (lis 18 #x8000) (ori 18 18 #x3140)
    (li 8 #x00) (lwbrx 7 18 8)
    (lis 9 #x003A) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
    (li 8 #x40) (lwbrx 7 18 8)
    (lis 9 #x0001) (ori 9 9 #x0001) (cmpw 7 9) (bne fail)
    (li 8 #x44) (lwbrx 7 18 8)
    (lis 9 #x4841) (ori 9 9 #x4B45) (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 5 8)
    (lis 9 #xA5EB) (ori 9 9 #x5453) (cmpw 7 9) (bne fail)

    ;; === Flush I-cache & branch directly into decrypted DOL @ 80020000h ===
    (lis 19 #x8002)
    (icbi 0 19)
    (isync)
    (lis 16 #x8000) (ori 16 16 #x4040)
    (mtctr 19)
    (bctrl)
    ;; Verify DOL executed live SC (#xC00), Paired-Singles, and stamped dol_ran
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
    (lis 6 #xBAD0) (ori 6 6 #x0263)
    (stw 6 0 4)
    (lis 4 #x8004) (ori 4 4 #x2000)
    (lwz 7 0 4) (stw 7 #x74 5)
    (lwz 7 #x60 5) (cmpwi 7 1) (bne fail)
    (lwz 7 #x64 5) (lis 9 #x5000) (ori 9 9 #x2000) (cmpw 7 9) (bne fail)
    (lwz 7 #x68 5) (lis 9 #x0A00) (cmpw 7 9) (bne fail)
    (lis 9 #xBA73) (ori 9 9 #x0263)
    (lwz 7 #x70 5) (cmpw 7 9) (bne fail)
    (lwz 7 #x74 5) (cmpw 7 9) (bne fail)

    ;; === Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h ===
    (lis 3 #xCD00)
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 6 2) (li 8 #x00) (stwbrx 6 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
    (li 6 3) (li 8 #x08) (stwbrx 6 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
    (lis 6 #x0000) (ori 6 6 #x6080)
    (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r3
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r3)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 0) (bne fail)
    (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 3) (bne fail)
    (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

    ;; Stamp pass verify = 600D0263h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0263)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0263)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 6. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 32768 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004))
(format t "round2-es: cmd ~D fd ~D ioctl ~2,'0X tid ~8,'0X_~8,'0X entry ~8,'0X result ~D irq ~8,'0X/~8,'0X~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00006200)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028))
(format t "round2-globals: ios ~8,'0X tid ~8,'0X_~8,'0X~%"
        (mem1-read32-le #x00003140)
        (mem1-read32-le #x00003180)
        (mem1-read32-le #x00003184))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "dol-exec: ran ~8,'0X sc-cnt ~D sc-arg ~8,'0X sc-ret ~8,'0X ps ~8,'0X ~8,'0X~%"
        (sys.gc::gc-read32 #x00004028)
        (sys.gc::gc-read32 #x00004030)
        (sys.gc::gc-read32 #x00004038)
        (sys.gc::gc-read32 #x0000403C)
        (sys.gc::gc-read32 #x00004050)
        (sys.gc::gc-read32 #x00004054))
(format t "mmu-dsi: ro ~8,'0X cnt ~D dar ~8,'0X dsisr ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x00004070)
        (sys.gc::gc-read32 #x00004060)
        (sys.gc::gc-read32 #x00004064)
        (sys.gc::gc-read32 #x00004068)
        (sys.gc::gc-read32 #x00004074))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004000)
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
