;;;; wii_lle_live_grand_milestone_batch275.lisp - Wii LLE Grand Milestone Batch 275:
;;;; Unified end-to-end live dual-CPU execution combining Batches 271-274:
;;;;   - Starlet Kernel Init (B272/B273):
;;;;       * FIQ banked R8..R12 (F1080000h..F10C0000h) vs SVC R8..R12 (5C080000h..5C0C0000h)
;;;;       * CP15 DACR (c3 = 00000001h)
;;;;       * Multi-SWI syscall dispatch (SWI #0x10 / #0x20 / #0x30)
;;;;       * HW_ALARM timer IRQ wakeup (HW_TIMER + 2, bit 0, W1C ARM & PPC flags)
;;;;       * Release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, unmask IRQ (0x53), WFI
;;;;   - Starlet Multi-Device Mini-IOS Server (B271/B272/B274, 10 live IPC rounds):
;;;;       * /dev/usb/oh1 (fd=7, OHCI1 0D060000h) open / ioctl 01h / close
;;;;       * /dev/sdio/slot1 (fd=6, SDHC1 0D080000h) open / ioctl 02h / close
;;;;       * /dev/es (fd=3) open / ioctl 0Ch (8-blk AES-128-CBC enc->dec + 2-blk raw HW SHA-1)
;;;;         / ioctl 42h (Thumb-1 BLX/BX helper -> (arg + 275h) ^ 5A5Ah into MEM1 & MEM2) / close
;;;;   - Broadway PPC32 Execution (B271/B272/B274):
;;;;       * dcbz + sync 32B cache-line zero check
;;;;       * GQR3 (u16, scale=1) / GQR4 (s8, scale=0) paired-singles 128B plaintext buffer
;;;;       * DBAT3 custom mapping (EA A0000000h..A001FFFFh -> PA 10000000h..1001FFFFh)
;;;;         verifying Starlet Thumb-1 output and writing token DBA70275h to MEM2[10010004h]
;;;;       * Live #x800 FPU Unavailable + #x700 Program Trap + #x400 ISI No-Execute
;;;;         + tlbie Hashed-PTE Remap (AAAA0275h -> 71B10275h)
;;;;       * Verifies all 10 IPC rounds, FIQ/SVC/SWI/alarm telemetry, AES/SHA-1 round-trip,
;;;;         and stamps verify = 600D0275h into MEM1[4010h].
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
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr (LE)    +14h: bway_thumb_mem1 (BE)
;;;     +04h: ipc_done  (LE)    +18h: bway_thumb_dbat (BE)
;;;     +08h: round_cnt (LE)    +1Ch: bway_alarm_cnt  (BE)
;;;     +10h: verify    (BE)    +20h: sha1_h0         (LE)
;;;   00005000h: Starlet telemetry block (LE, 98h bytes)
;;;     +00h: alarm_cnt         +3Ch: swi_cnt (3)
;;;     +04h: ios_boot          +40h: swi_last_num (30h)
;;;     +08h: rst_post          +44h..+4Ch: swi10/20/30 results
;;;     +0Ch: ahbprot_pre       +50h..+60h: fiq_r8..fiq_r12
;;;     +10h: ahbprot_post      +64h..+74h: svc_r8..svc_r12
;;;     +14h: open_count (3)    +78h: enc_aes_irq
;;;     +18h: ioctl_count (4)   +7Ch: dec_aes_irq
;;;     +1Ch: close_count (3)   +80h: sha_irq
;;;     +20h: fd_open (0)       +84h..+94h: sha1_h0..h4
;;;     +24h: last_cmd (2)
;;;     +28h: alarm_val (2)
;;;     +2Ch: thumb_lr (FFFF0468h)
;;;     +30h: cp15_dacr (1)
;;;     +34h: fiq_cpsr (D1h)
;;;     +38h: svc_cpsr (53h)
;;;   00005100h: Broadway Exc / MMU buffer (BE)
;;;   00005200h..0000521Fh: Broadway dcbz 32B scratch line (pre-filled DEADBEEFh)
;;;   00005300h: Broadway GQR3/GQR4 input & raw store readback buffer (BE)
;;;   00006000h..0000627Fh: 10 IPC command structs (40h bytes each, LE)
;;;   00006300h..0000637Fh: Broadway 128B GQR/PS plaintext buffer (BE)
;;;   00006400h..0000647Fh: Starlet 128B AES-128-CBC ciphertext scratch
;;;   00006500h..0000657Fh: Starlet 128B AES-128-CBC decrypted output buffer
;;;   00006580h..0000658Bh: OHCI1 snapshot (LE)
;;;   00006590h..0000659Bh: SDHC1 snapshot (LE)
;;;   000065A0h..000065A3h: Thumb-1 result in MEM1 (LE: 00004EF3h)
;;; Shared MEM2 layout (via DBAT3 EA A0010000h -> PA 10010000h):
;;;   10010000h: Thumb-1 result written by Starlet (LE: 00004EF3h)
;;;   10010004h: Broadway reply token via DBAT3 (BE: DBA70275h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 regions, MEM2 target, and 64 KiB Hashed Page Table (PA 00100000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005200 (ash i 2)) #xDEADBEEF))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005300 (ash i 2)) 0))
(dotimes (i 384)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))
(sys.gc::gc-write32 #x10010000 0)
(sys.gc::gc-write32 #x10010004 0)

;; Seed FP doublewords for #x800 FPU Unavailable: f2 = 2.0d, f3 = 3.0d (fadd -> 5.0d).
(sys.gc::gc-write32 #x00005130 #x40000000)
(sys.gc::gc-write32 #x00005134 #x00000000)
(sys.gc::gc-write32 #x00005138 #x40080000)
(sys.gc::gc-write32 #x0000513C #x00000000)

;; Seed quantized integer inputs for GQR3 (u16, scale=1) and GQR4 (s8, scale=0).
(write-ppc-words #x00005300
                 '(#x00640190   ; q3_u16_in = (100, 400)
                   #xF62A0000)) ; q4_s8_in  = (-10, 42)

;; Seed target physical pages for live tlbie PTE remap.
(sys.gc::gc-write32 #x00042000 #xAAAA0275)
(sys.gc::gc-write32 #x00043000 #x71B10275)

;; Install RW (PP=2) primary PTE mapping EA 50002000h -> PA 00042000h under SR5.
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *pte5* (install-pte *htab* *vsid5* #x50002000 0 #x00042000 2))

;; Program AES-128 title key into OTP slots 24..27.
(let ((slot 24))
  (dolist (k '(#x10203040 #x50607080 #x90A0B0C0 #xD0E0F001))
    (starlet-set-otp-word slot k)
    (setq slot (+ slot 1))))

;; Scrub AES/SHA hardware state so Starlet must execute live crypto.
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
(starlet-sram-write32 #x000 #xEA00016E) ; Reset -> main (5C0h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEA00001C) ; SVC   -> svc  (080h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000048) ; IRQ   -> irq  (140h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet Multi-SWI dispatcher @ SRAM 080h.
(let ((svc-words
       '(#xE51E4004 #xE3C444FF #xE5814040 #xE591303C #xE2833001 #xE581303C #xE3540010 #x0A000004
         #xE3540020 #x0A000005 #xE3540030 #x0A000007 #xE1B0F00E #xE2800C01 #xE5810044 #xE1B0F00E
         #xE59F2020 #xE0200002 #xE5810048 #xE1B0F00E #xE59F2014 #xE0800002 #xE59F2010 #xE0200002
         #xE581004C #xE1B0F00E #x5A5A0275 #x00000275 #xA5A50000))
      (off #x080))
  (dolist (w svc-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet unified IRQ handler @ SRAM 140h.
(let ((irq-words
       '(#xE59FA39C #xE59F739C #xE59A9038 #xE3190001 #x0A000005 #xE5972000 #xE2822001 #xE5872000
         #xE3A04001 #xE58A4038 #xE58A4030 #xE3190101 #x0A0000DA #xE59A8000 #xE5981000 #xE5871024
         #xE3510001 #x0A000004 #xE3510006 #x0A000019 #xE3510002 #x0A0000BF #xEA0000C9 #xE598200C
         #xE59F3344 #xE1520003 #x0A000006 #xE59F333C #xE1520003 #x0A000005 #xE59F3334 #xE1520003
         #x0A000004 #xEA0000BE #xE3A02007 #xEA000002 #xE3A02006 #xEA000000 #xE3A02003 #xE5882008
         #xE5882004 #xE5872020 #xE5972014 #xE2822001 #xE5872014 #xEA0000B4 #xE5982008 #xE3520007
         #x0A000004 #xE3520006 #x0A000013 #xE3520003 #x0A000024 #xEA0000AA #xE598200C #xE3520001
         #x1A0000A7 #xE5986018 #xE59F42C8 #xE5942000 #xE5862000 #xE5942004 #xE5862004 #xE5942048
         #xE5862008 #xE3A02000 #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA00009B #xE598200C
         #xE3520002 #x1A000096 #xE5986018 #xE59F4288 #xE5942040 #xE5862000 #xE59420FC #xE5862004
         #xE59F2278 #xE584202C #xE594202C #xE5862008 #xE3A02000 #xE5882004 #xE5972018 #xE2822001
         #xE5872018 #xEA000088 #xE5972020 #xE3520003 #x1A000083 #xE598200C #xE352000C #x0A000002
         #xE3520042 #x0A000061 #xEA00007D #xE5985010 #xE5986014 #xE3560080 #x1A000079 #xE5989018
         #xE3A0200C #xE58A2038 #xE58A2030 #xE59FB210 #xE3A02018 #xE3821102 #xE58A11EC #xE59A11F0
         #xE58B100C #xE2822001 #xE352001C #xBAFFFFF8 #xE59F11F0 #xE58B1010 #xE59F11EC #xE58B1010
         #xE59F11E8 #xE58B1010 #xE59F11E4 #xE58B1010 #xE59F41E0 #xE58B5004 #xE58B4008 #xE59F11D8
         #xE58B1000 #xE59A1038 #xE5871078 #xE3A01004 #xE58A1038 #xE58A1030 #xE3A02018 #xE3821102
         #xE58A11EC #xE59A11F0 #xE58B100C #xE2822001 #xE352001C #xBAFFFFF8 #xE59F1188 #xE58B1010
         #xE59F1184 #xE58B1010 #xE59F1180 #xE58B1010 #xE59F117C #xE58B1010 #xE58B4004 #xE58B9008
         #xE59F1178 #xE58B1000 #xE59A1038 #xE587107C #xE3A01004 #xE58A1038 #xE58A1030 #xE59FC160
         #xE59F1160 #xE58C1008 #xE59F115C #xE58C100C #xE59F1158 #xE58C1010 #xE59F1154 #xE58C1014
         #xE59F1150 #xE58C1018 #xE58C9004 #xE59F1148 #xE58C1000 #xE59A1038 #xE5871080 #xE3A01008
         #xE58A1038 #xE58A1030 #xE59F4130 #xE59C1008 #xE5841000 #xE5871084 #xE59C100C #xE5871088
         #xE59C1010 #xE587108C #xE59C1014 #xE5871090 #xE59C1018 #xE5871094 #xE3A02080 #xE5882004
         #xE5972018 #xE2822001 #xE5872018 #xEA00001E #xE5980010 #xE59F10E8 #xE59F20E8 #xE59F40E8
         #xE1A0500E #xE12FFF34 #xE587E02C #xE1A0E005 #xE5986018 #xE5860000 #xE59F50D0 #xE5850000
         #xE3A02000 #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA00000C #xE5982008 #xE5973020
         #xE1520003 #x1A000006 #xE3A02000 #xE5872020 #xE5882004 #xE597201C #xE2822001 #xE587201C
         #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
         #xE25EF004 #x0D800000 #x00005000 #x4F483130 #x53443130 #x45530001 #x0D060000 #x0D080000
         #x000E0101 #x0D020000 #x00010203 #x04050607 #x08090A0B #x0C0D0E0F #x00006400 #xD0000007
         #xD8000007 #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #xC0000001
         #x00004020 #x00000275 #x00005A5A #x0D400581 #x10010000))
      (off #x140))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Thumb-1 helper @ SRAM 580h (entered at 0D400581h):
;;      ADDS R0, R0, R1  (1840h) ; R0 = arg + 0x275
;;      EORS R0, R2      (4050h) ; R0 = (arg + 0x275) ^ 0x5A5A
;;      BX   LR          (4770h) ; return to ARM caller
;;      NOP              (46C0h)
(starlet-sram-write32 #x580 #x40501840)
(starlet-sram-write32 #x584 #x46C04770)

;; 5. Install Starlet main @ SRAM 5C0h.
(let ((main-words
       '(#xE59FA0F8 #xE59F70F8 #xE59FD0F8 #xE59F10F8 #xE5871004 #xE3A02001 #xEE032F10 #xEE133F10
         #xE5873030 #xE59F80E4 #xE59F90E4 #xE59FA0E4 #xE59FB0E4 #xE59FC0E4 #xE321F0D1 #xE10F2000
         #xE5872034 #xE59F80D8 #xE59F90D8 #xE59FA0D8 #xE59FB0D8 #xE59FC0D8 #xE5878050 #xE5879054
         #xE587A058 #xE587B05C #xE587C060 #xE321F0D3 #xE5878064 #xE5879068 #xE587A06C #xE587B070
         #xE587C074 #xE1A01007 #xE3A00001 #xEF000010 #xE59F00A0 #xEF000020 #xE3A00A01 #xEF000030
         #xE59FA058 #xE3A02010 #xE58A200C #xE59F2088 #xE58A203C #xE59A2010 #xE2822002 #xE58A2014
         #xE5872028 #xE321F053 #xE10F2000 #xE5872038 #xE59A2194 #xE3822020 #xE58A2194 #xE5872008
         #xE59A3064 #xE587300C #xE3E02000 #xE58A2064 #xE59A3064 #xE5873010 #xEE070F90 #xEAFFFFFD
         #x0D800000 #x00005000 #xFFFF0E00 #xB0070275 #x5C080000 #x5C090000 #x5C0A0000 #x5C0B0000
         #x5C0C0000 #xF1080000 #xF1090000 #xF10A0000 #xF10B0000 #xF10C0000 #x12340000 #x40000001))
      (off #x5C0))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 6. Broadway real-mode exception vectors (MSR[DR]=0):
(write-ppc-words
 #x00000400
 (sys.gc::ppu-assemble
  '((li 14 #x5100)
    (lwz 15 #x10 14) (addi 15 15 1) (stw 15 #x10 14) ; isi_cnt++
    (mfspr 15 26) (stw 15 #x14 14)                   ; isi_srr0 = SRR0
    (mfspr 15 27) (stw 15 #x18 14)                   ; isi_srr1 = SRR1
    (mflr 15) (mtspr 26 15)                          ; SRR0 = LR
    (rfi))
  #x400))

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

(write-ppc-words
 #x00000700
 (sys.gc::ppu-assemble
  '((li 14 #x5100)
    (lwz 15 #x08 14) (addi 15 15 1) (stw 15 #x08 14) ; pgm_cnt++
    (mfspr 15 27) (stw 15 #x0C 14)                   ; pgm_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x700))

(write-ppc-words
 #x00000800
 (sys.gc::ppu-assemble
  '((li 14 #x5100)
    (lwz 15 #x00 14) (addi 15 15 1) (stw 15 #x00 14) ; fpu_cnt++
    (mfspr 15 27) (stw 15 #x04 14)                   ; fpu_srr1 = SRR1
    (ori 15 15 #x2000) (mtspr 27 15)                ; enable MSR.FP in SRR1
    (rfi))
  #x800))

;; 7. Broadway main at physical 00010000h (EA 80010000h).
;;    Long-lived regs (survive #x500 clobbering r8..r12):
;;      r14=telem(80005000h), r15=mb(80004000h), r16=gqr_buf(80005300h),
;;      r17=in_buf(80006300h), r18=ct_buf(80006400h), r19=out_buf(80006500h),
;;      r20=ipc_base(80006000h), r21=dcbz_buf(80005200h).
(let* ((pte-w1-ea (logior #x80000000 (+ *pte5* 4)))
       (pte-w1-hi (ldb (byte 16 16) pte-w1-ea))
       (pte-w1-lo (ldb (byte 16 0) pte-w1-ea))
       (prog
        `(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
          ;; Enable HID2.LSQE | HID2.PSE
          (lis 4 #xA000) (mtspr 920 4)
          ;; GQR0=0 (float32), GQR3=01050105h (u16 scale=1), GQR4=00060006h (s8 scale=0)
          (li 4 0) (mtspr 912 4)
          (lis 4 #x0105) (ori 4 4 #x0105) (mtspr 915 4)
          (lis 4 #x0006) (ori 4 4 #x0006) (mtspr 916 4)
          ;; Base pointers
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 15 #x8000) (ori 15 15 #x4000)
          (lis 16 #x8000) (ori 16 16 #x5300)
          (lis 17 #x8000) (ori 17 17 #x6300)
          (lis 18 #x8000) (ori 18 18 #x6400)
          (lis 19 #x8000) (ori 19 19 #x6500)
          (lis 20 #x8000) (ori 20 20 #x6000)
          (lis 21 #x8000) (ori 21 21 #x5200)

          ;; === dcbz 32-byte cache-line zero check ===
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

          ;; === GQR3 (u16) & GQR4 (s8) -> 128B plaintext buffer (6300h) ===
          (psq_l 1 #x00 16 0 3)
          (psq_st 1 #x00 17 0 0)
          (psq_st 1 #x10 16 0 3)
          (psq_l 2 #x04 16 0 4)
          (psq_st 2 #x08 17 0 0)
          (psq_st 2 #x18 16 0 4)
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

          ;; === Round 1: IOS_OPEN "/dev/usb/oh1" (4F483130h) @ 6000h ===
          (li 6 1) (li 8 #x00) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 20 8)
          (lis 6 #x4F48) (ori 6 6 #x3130) (li 8 #x0C) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r1
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r1)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 20 8) (cmpwi 7 7) (bne fail)

          ;; === Round 2: IOS_IOCTL OHCI1 probe (fd=7, ioctl=1) @ 6040h ===
          (addi 22 20 #x40)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 7) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 1) (li 8 #x0C) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6580) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 12) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r2
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r2)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x80) (lwbrx 7 19 8) (cmpwi 7 #x10) (bne fail)
          (li 8 #x84) (lwbrx 7 19 8) (cmpwi 7 0) (bne fail)
          (li 8 #x88) (lwbrx 7 19 8) (cmpwi 7 #x02) (bne fail)

          ;; === Round 3: IOS_CLOSE fd=7 @ 6080h ===
          (addi 22 20 #x80)
          (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 7) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r3
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r3)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)

          ;; === Round 4: IOS_OPEN "/dev/sdio/slot1" (53443130h) @ 60C0h ===
          (addi 22 20 #xC0)
          (li 6 1) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 22 8)
          (lis 6 #x5344) (ori 6 6 #x3130) (li 8 #x0C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r4
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r4)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 6) (bne fail)

          ;; === Round 5: IOS_IOCTL SDHC1 probe (fd=6, ioctl=2) @ 6100h ===
          (addi 22 20 #x100)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 6) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 2) (li 8 #x0C) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6590) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 12) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6100) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r5
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r5)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6100) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x90) (lwbrx 7 19 8) (lis 9 #x0100) (ori 9 9 #x32B2) (cmpw 7 9) (bne fail)
          (li 8 #x98) (lwbrx 7 19 8) (lis 9 #x000E) (ori 9 9 #x0103) (cmpw 7 9) (bne fail)

          ;; === Round 6: IOS_CLOSE fd=6 @ 6140h ===
          (addi 22 20 #x140)
          (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 6) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6140) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r6
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r6)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6140) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)

          ;; === Round 7: IOS_OPEN "/dev/es" (45530001h) @ 6180h ===
          (addi 22 20 #x180)
          (li 6 1) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 22 8)
          (lis 6 #x4553) (ori 6 6 #x0001) (li 8 #x0C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6180) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r7
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r7)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6180) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 3) (bne fail)

          ;; === Round 8: IOS_IOCTL /dev/es 0Ch (AES-128-CBC + 2-blk raw SHA-1) @ 61C0h ===
          (addi 22 20 #x1C0)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 3) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 #x0C) (li 8 #x0C) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6300) (li 8 #x10) (stwbrx 6 22 8)
          (li 6 128) (li 8 #x14) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6500) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 128) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x61C0) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r8
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r8)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x61C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 128) (bne fail)

          ;; === Round 9: IOS_IOCTL /dev/es 42h (Thumb-1 BLX/BX helper) @ 6200h ===
          (addi 22 20 #x200)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 3) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 #x42) (li 8 #x0C) (stwbrx 6 22 8)
          (li 6 #x1234) (li 8 #x10) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x65A0) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 4) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6200) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r9
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r9)
          (lis 3 #xCD00)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6200) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #xA0) (lwbrx 7 19 8) (li 9 #x4EF3) (cmpw 7 9) (bne fail)
          (stw 7 #x14 15)                     ; mb.bway_thumb_mem1

          ;; === Round 10: IOS_CLOSE fd=3 @ 6240h ===
          (addi 22 20 #x240)
          (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 3) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6240) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r10
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r10)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6240) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x20) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Verify AES-128-CBC round-trip, ciphertext diff, SHA-1 H0, GQR raw ===
          (lwz 4 #x00 17) (lwz 5 #x00 18) (cmpw 4 5) (beq fail)
          (lwz 4 #x40 17) (lwz 5 #x40 18) (cmpw 4 5) (beq fail)
          (li 8 0)
          cmp_loop
          (lwzx 4 17 8)
          (lwzx 5 19 8)
          (cmpw 4 5) (bne fail)
          (addi 8 8 4)
          (cmpwi 8 128) (blt cmp_loop)
          (li 8 #x20) (lwbrx 7 15 8) (lis 9 #xFF17) (ori 9 9 #xF9FB) (cmpw 7 9) (bne fail)
          (lwz 7 #x10 16) (lis 9 #x0064) (ori 9 9 #x0190) (cmpw 7 9) (bne fail)
          (lhz 7 #x18 16) (li 9 0) (ori 9 9 #xF62A) (cmpw 7 9) (bne fail)

          ;; === Wait for HW_ALARM IRQ (alarm_cnt >= 1 in MEM1[5000h]) ===
          wait_alarm
          (li 8 #x00) (lwbrx 7 14 8) (cmpwi 7 0) (beq wait_alarm)
          (stw 7 #x1C 15)                     ; mb.bway_alarm_cnt

          ;; === Verify Starlet FIQ/SVC R8..R12 isolation, DACR, and SWI telemetry ===
          (li 8 #x30) (lwbrx 7 14 8) (cmpwi 7 1) (bne fail)
          (li 8 #x3C) (lwbrx 7 14 8) (cmpwi 7 3) (bne fail)
          (li 8 #x40) (lwbrx 7 14 8) (cmpwi 7 #x30) (bne fail)
          (li 8 #x44) (lwbrx 7 14 8) (li 9 #x0101) (cmpw 7 9) (bne fail)
          (li 8 #x48) (lwbrx 7 14 8) (lis 9 #x486E) (ori 9 9 #x0275) (cmpw 7 9) (bne fail)
          (li 8 #x4C) (lwbrx 7 14 8) (lis 9 #xA5A5) (ori 9 9 #x1275) (cmpw 7 9) (bne fail)
          (li 8 #x50) (lwbrx 7 14 8) (lis 9 #xF108) (cmpw 7 9) (bne fail)
          (li 8 #x60) (lwbrx 7 14 8) (lis 9 #xF10C) (cmpw 7 9) (bne fail)
          (li 8 #x64) (lwbrx 7 14 8) (lis 9 #x5C08) (cmpw 7 9) (bne fail)
          (li 8 #x74) (lwbrx 7 14 8) (lis 9 #x5C0C) (cmpw 7 9) (bne fail)

          ;; === Custom DBAT3 Remap: EA A0000000h..A001FFFFh -> PA 10000000h..1001FFFFh ===
          (lis 4 #xA000) (ori 4 4 #x0002) (mtspr 542 4) ; DBAT3U
          (lis 4 #x1000) (ori 4 4 #x0012) (mtspr 543 4) ; DBAT3L
          (sync) (isync)
          (lis 23 #xA001)
          (li 8 #x00) (lwbrx 7 23 8)
          (stw 7 #x18 15)                     ; mb.bway_thumb_dbat
          (li 9 #x4EF3) (cmpw 7 9) (bne fail)
          (lwz 6 #x14 15) (cmpw 7 6) (bne fail)
          (lis 6 #xDBA7) (ori 6 6 #x0275)
          (stw 6 #x04 23)                     ; MEM2[10010004h] = DBA70275h

          ;; === Live Broadway FPU (#x800) + Program (#x700) + ISI (#x400) + tlbie Remap ===
          (mfmsr 4) (xori 4 4 #x8000) (mtmsr 4) ; disable MSR.EE
          (lis 12 #x8000) (ori 12 12 #x5100)
          (lfd 2 #x30 12)                     ; f2 = 2.0d
          (lfd 3 #x38 12)                     ; f3 = 3.0d
          (mfmsr 4) (xori 4 4 #x2000) (mtmsr 4) ; clear MSR.FP
          (fadd 1 2 3)                        ; #x800 -> lazy FP -> f1 = 5.0d
          (stfd 1 #x28 12)
          (twi 31 0 0)                        ; #x700 Program Trap
          (lis 4 #x1000) (ori 4 4 #x0106) (mtsr 6 4) ; SR6.N=1
          (lis 4 #x6000) (mtctr 4) (bctrl)    ; #x400 ISI No-Execute
          (lis 4 #x0010) (mtspr 25 4)         ; SDR1 = 00100000h
          (li 4 #x0105) (mtsr 5 4)            ; SR5 VSID=000105h
          (lis 4 #x5000) (ori 4 4 #x2000)
          (lwz 7 0 4) (stw 7 #x1C 12)         ; pte_before = AAAA0275h
          (lis 6 ,pte-w1-hi) (ori 6 6 ,pte-w1-lo)
          (lis 7 #x0004) (ori 7 7 #x3002) (stw 7 0 6)
          (tlbie 4) (sync) (isync)
          (lwz 7 0 4) (stw 7 #x20 12)         ; pte_after  = 71B10275h

          ;; Verify exception & MMU telemetry on-CPU
          (lwz 7 #x00 12) (cmpwi 7 1) (bne fail)
          (lwz 7 #x28 12) (lis 9 #x4014) (cmpw 7 9) (bne fail)
          (lwz 7 #x08 12) (cmpwi 7 1) (bne fail)
          (lwz 7 #x0C 12) (lis 9 #x0002) (ori 9 9 #x2032) (cmpw 7 9) (bne fail)
          (lwz 7 #x10 12) (cmpwi 7 1) (bne fail)
          (lwz 7 #x14 12) (lis 9 #x6000) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 12) (lis 9 #x1000) (ori 9 9 #x2032) (cmpw 7 9) (bne fail)
          (lwz 7 #x1C 12) (lis 9 #xAAAA) (ori 9 9 #x0275) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 12) (lis 9 #x71B1) (ori 9 9 #x0275) (cmpw 7 9) (bne fail)

          ;; Stamp pass verify = 600D0275h (BE) into MEM1[4010h]
          ;; Reload r5 = 80004000h because #x400/#x700/#x800 handlers clobber r14/r15
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 9 #x600D) (ori 9 9 #x0275)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 9 #xDEAD) (ori 9 9 #x0275)
          (stw 9 #x10 5)
          spin
          (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 8. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 65536 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X dacr ~8,'0X fiq-cpsr ~2,'0X svc-cpsr ~2,'0X~%"
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005030)
        (logand (mem1-read32-le #x00005034) #xFF)
        (logand (mem1-read32-le #x00005038) #xFF))
(format t "fiq-bank: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00005054)
        (mem1-read32-le #x00005058)
        (mem1-read32-le #x0000505C)
        (mem1-read32-le #x00005060))
(format t "svc-bank: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00005068)
        (mem1-read32-le #x0000506C)
        (mem1-read32-le #x00005070)
        (mem1-read32-le #x00005074))
(format t "swi: cnt ~D last ~2,'0X r10 ~8,'0X r20 ~8,'0X r30 ~8,'0X~%"
        (mem1-read32-le #x0000503C)
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C))
(format t "alarm: val ~8,'0X cnt ~D bway-cnt ~D~%"
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x00005000)
        (sys.gc::gc-read32 #x0000401C))
(format t "ohci1: rev ~8,'0X ctrl ~8,'0X rha ~8,'0X sdhc1: caps ~8,'0X ver ~8,'0X clk ~8,'0X~%"
        (mem1-read32-le #x00006580)
        (mem1-read32-le #x00006584)
        (mem1-read32-le #x00006588)
        (mem1-read32-le #x00006590)
        (mem1-read32-le #x00006594)
        (mem1-read32-le #x00006598))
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
        (sys.gc::gc-read32 #x00006300)
        (sys.gc::gc-read32 #x00006304)
        (sys.gc::gc-read32 #x00005310)
        (sys.gc::gc-read32 #x00006308)
        (sys.gc::gc-read32 #x0000630C)
        (sys.gc::gc-read8 #x00005318)
        (sys.gc::gc-read8 #x00005319)
        (sys.gc::gc-read32 #x0000637C))
(format t "es-crypto: irq ~8,'0X/~8,'0X/~8,'0X ct-diff ~D/~D match ~D~%"
        (mem1-read32-le #x00005078)
        (mem1-read32-le #x0000507C)
        (mem1-read32-le #x00005080)
        (if (/= (sys.gc::gc-read32 #x00006400) (sys.gc::gc-read32 #x00006300)) 1 0)
        (if (/= (sys.gc::gc-read32 #x00006440) (sys.gc::gc-read32 #x00006340)) 1 0)
        (let ((ok 1))
          (dotimes (i 32)
            (when (/= (sys.gc::gc-read32 (+ #x00006500 (ash i 2)))
                      (sys.gc::gc-read32 (+ #x00006300 (ash i 2))))
              (setq ok 0)))
          ok))
(format t "es-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005084)
        (mem1-read32-le #x00005088)
        (mem1-read32-le #x0000508C)
        (mem1-read32-le #x00005090)
        (mem1-read32-le #x00005094)
        (mem1-read32-le #x00004020))
(format t "thumb-dbat3: mem1 ~8,'0X mem2 ~8,'0X lr ~8,'0X bway-mem1 ~8,'0X bway-dbat ~8,'0X token ~8,'0X~%"
        (mem1-read32-le #x000065A0)
        (mem1-read32-le #x10010000)
        (mem1-read32-le #x0000502C)
        (sys.gc::gc-read32 #x00004014)
        (sys.gc::gc-read32 #x00004018)
        (sys.gc::gc-read32 #x10010004))
(format t "fpu: cnt ~D srr1 ~8,'0X f1 ~8,'0X~8,'0X pgm: cnt ~D srr1 ~8,'0X isi: cnt ~D srr0 ~8,'0X srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x0000512C)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118))
(format t "tlbie: before ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120))
(format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D reply ~8,'0X fd-open ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00005020)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
