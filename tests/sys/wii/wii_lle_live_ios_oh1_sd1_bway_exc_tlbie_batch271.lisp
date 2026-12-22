;;;; wii_lle_live_ios_oh1_sd1_bway_exc_tlbie_batch271.lisp - Wii LLE Batch 271:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/usb/oh1 (fd=7, OHCI1 0D060000h) +
;;;; /dev/sdio/slot1 (fd=6, SDHC1 0D080000h) 6-Round IPC Server +
;;;; Broadway Live FPU (#x800) / Program (#x700) / ISI (#x400) Exception Recovery
;;;; & tlbie Hashed-PTE Remap.
;;;;
;;;;   6-round IOS-style IPC workflow running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/usb/oh1" 4F483130h) @ 00006000h
;;;;                -> Starlet assigns fd=7, writes result=7, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=7, ioctl=01h, out_ptr=00006480h, out_len=12) @ 00006040h
;;;;                -> Starlet reads live OHCI1 (0D060000h: HcRevision, HcControl,
;;;;                   HcRhDescriptorA) into MEM1[6480h..6488h], sets result=0, replies 00006040h.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=7) @ 00006080h
;;;;                -> Starlet closes fd=7, clears fd_open=0, sets result=0, replies 00006080h.
;;;;     - Round 4: IOS_OPEN (cmd=1, tag="/dev/sdio/slot1" 53443130h) @ 000060C0h
;;;;                -> Starlet assigns fd=6, writes result=6, replies 000060C0h via Y1.
;;;;     - Round 5: IOS_IOCTL (cmd=6, fd=6, ioctl=02h, out_ptr=00006490h, out_len=12) @ 00006100h
;;;;                -> Starlet probes live SDHC1 (0D080000h: Capabilities, HostVersion 0FCh,
;;;;                   ClockControl 02Ch after enabling 000E0101h) into MEM1[6490h..6498h],
;;;;                   sets result=0, replies 00006100h.
;;;;     - Round 6: IOS_CLOSE (cmd=2, fd=6) @ 00006140h
;;;;                -> Starlet closes fd=6, clears fd_open=0, sets result=0, replies 00006140h.
;;;;   Broadway verifies all 6 IPC rounds + OHCI1 & SDHC1 register readbacks, then
;;;;   runs live exception & MMU recovery:
;;;;     - FPU Unavail (#x800): clear MSR.FP, execute fadd f1, f2, f3 (2.0 + 3.0) -> handler
;;;;       sets SRR1.FP=1, increments fpu_cnt, rfi re-executes fadd cleanly (f1 = 5.0d).
;;;;     - Program Trap (#x700): execute twi 31, 0, 0 -> handler increments pgm_cnt,
;;;;       records SRR1 (00022032h), advances SRR0 += 4, rfi.
;;;;     - ISI No-Execute (#x400): SR6.N=1, bctrl to EA 60000000h -> handler increments
;;;;       isi_cnt, saves SRR0/SRR1 (10002032h), sets SRR0 = LR, rfi.
;;;;     - tlbie Hashed-PTE Remap: read EA 50002000h -> PA 00042000h (AAAA0271h), remap
;;;;       PTE word 1 to PA 00043000h (71B10271h), tlbie + sync + isync, read back 71B10271h.
;;;;   Broadway verifies all exception/MMU fields on-CPU and stamps verify = 600D0271h.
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
;;;   00004000h: IPC mailbox (LE except verify BE)
;;;     +00h: reply_ptr    (last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done     (Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count  (Broadway #x500 IRQ handler increments)
;;;     +10h: verify       (Broadway main writes BE 600D0271h pass / DEAD0271h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070271h)     +14h: ioctl_count (2)
;;;     +04h: rst_post     (FFFFFFFFh)     +18h: close_count (2)
;;;     +08h: ahbprot_pre  (00000000h)     +1Ch: fd_open     (0)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +20h: last_cmd    (2)
;;;     +10h: open_count   (2)
;;;   00005100h: Broadway Exc / MMU buffer (BE)
;;;     +00h: fpu_cnt      (1)
;;;     +04h: fpu_srr1     (00000032h = MSR with FP=0)
;;;     +08h: pgm_cnt      (1)
;;;     +0Ch: pgm_srr1     (00022032h = MSR | SRR1_PROG_TRAP)
;;;     +10h: isi_cnt      (1)
;;;     +14h: isi_srr0     (60000000h)
;;;     +18h: isi_srr1     (10002032h = MSR | SRR1_ISI_NOEXEC)
;;;     +1Ch: pte_before   (AAAA0271h from EA 50002000h -> PA 00042000h)
;;;     +20h: pte_after    (71B10271h from EA 50002000h -> PA 00043000h)
;;;     +28h: fpu_hi       (40140000h stored from f1 = 5.0d after fadd re-exec)
;;;     +2Ch: fpu_lo       (00000000h)
;;;     +30h: seed_a_hi/lo (40000000_00000000h = 2.0d for f2)
;;;     +38h: seed_b_hi/lo (40080000_00000000h = 3.0d for f3)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/usb/oh1" (LE)
;;;   00006040h: Round 2 IOS_IOCTL OHCI1 probe (LE)
;;;   00006080h: Round 3 IOS_CLOSE fd=7 (LE)
;;;   000060C0h: Round 4 IOS_OPEN  "/dev/sdio/slot1" (LE)
;;;   00006100h: Round 5 IOS_IOCTL SDHC1 probe (LE)
;;;   00006140h: Round 6 IOS_CLOSE fd=6 (LE)
;;;   00006480h: OHCI1 register snapshot (LE: HcRevision, HcControl, HcRhDescriptorA)
;;;   00006490h: SDHC1 register snapshot (LE: Capabilities, HostVersion, ClockControl)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), exc/MMU (5100h), IPC/MMIO (6000h..64FFh),
;; and 64 KiB Hashed Page Table (PA 00100000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16384)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Seed FP doublewords: f2 = 2.0d, f3 = 3.0d (fadd -> 5.0d = 40140000_00000000h).
(sys.gc::gc-write32 #x00005130 #x40000000)
(sys.gc::gc-write32 #x00005134 #x00000000)
(sys.gc::gc-write32 #x00005138 #x40080000)
(sys.gc::gc-write32 #x0000513C #x00000000)

;; Seed target physical pages for live tlbie PTE remap.
(sys.gc::gc-write32 #x00042000 #xAAAA0271)
(sys.gc::gc-write32 #x00043000 #x71B10271)

;; Install RW (PP=2) primary PTE mapping EA 50002000h -> PA 00042000h under SR5.
(defparameter *htab* #x00100000)
(defparameter *vsid5* #x000105)
(defparameter *pte5* (install-pte *htab* *vsid5* #x50002000 0 #x00042000 2))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA00008E) ; Reset -> main (240h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/usb/oh1 (fd=7) + /dev/sdio/slot1 (fd=6) IRQ handler @ SRAM 080h..207h.
;;    Handles:
;;      cmd=1 (IOS_OPEN):  4F483130h -> fd=7, 53443130h -> fd=6
;;      cmd=6 (IOS_IOCTL): fd=7 ioctl=01h -> OHCI1 0D060000h (HcRevision, HcControl, HcRhDescriptorA)
;;                         fd=6 ioctl=02h -> SDHC1 0D080000h (Capabilities, HostVersion 0FCh, ClockControl 02Ch)
;;      cmd=2 (IOS_CLOSE): closes active fd_open
(let ((irq-words
       '(#xE59FA164 #xE59F7164 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A000014 #xE3510002 #x0A00003C #xEA000046 #xE598200C #xE59F3138 #xE1520003 #x0A000003
         #xE59F3130 #xE1520003 #x0A000002 #xEA00003E #xE3A02007 #xEA000000 #xE3A02006 #xE5882008
         #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA000036 #xE5982008 #xE3520007
         #x0A000002 #xE3520006 #x0A000011 #xEA00002E #xE598200C #xE3520001 #x1A00002B #xE5986018
         #xE59F40D4 #xE5942000 #xE5862000 #xE5942004 #xE5862004 #xE5942048 #xE5862008 #xE3A02000
         #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00001F #xE598200C #xE3520002 #x1A00001A
         #xE5986018 #xE59F4094 #xE5942040 #xE5862000 #xE59420FC #xE5862004 #xE59F2084 #xE584202C
         #xE594202C #xE5862008 #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C
         #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018
         #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x4F483130 #x53443130 #x0D060000
         #x0D080000 #x000E0101))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 240h..29Fh:
;;    Write ios_boot marker (B0070271h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070271))
      (off #x240))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Broadway real-mode exception vectors (MSR[DR]=0):

;; 0x400 ISI handler: record SRR0/SRR1, increment isi_cnt, return to caller via SRR0 = LR.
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

;; 0x500 External interrupt handler (Hollywood IPC ACK from Starlet).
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

;; 0x700 Program handler: increment pgm_cnt, save SRR1, advance SRR0 += 4, rfi.
(write-ppc-words
 #x00000700
 (sys.gc::ppu-assemble
  '((li 14 #x5100)
    (lwz 15 #x08 14) (addi 15 15 1) (stw 15 #x08 14) ; pgm_cnt++
    (mfspr 15 27) (stw 15 #x0C 14)                   ; pgm_srr1 = SRR1
    (mfspr 15 26) (addi 15 15 4) (mtspr 26 15)       ; SRR0 += 4
    (rfi))
  #x700))

;; 0x800 FP Unavailable handler: increment fpu_cnt, save SRR1, set MSR.FP (2000h) in SRR1, rfi.
(write-ppc-words
 #x00000800
 (sys.gc::ppu-assemble
  '((li 14 #x5100)
    (lwz 15 #x00 14) (addi 15 15 1) (stw 15 #x00 14) ; fpu_cnt++
    (mfspr 15 27) (stw 15 #x04 14)                   ; fpu_srr1 = SRR1
    (ori 15 15 #x2000) (mtspr 27 15)                ; enable MSR.FP in SRR1
    (rfi))
  #x800))

;; 5. Broadway main at physical 00010000h (EA 80010000h).
(let* ((pte-w1-ea (logior #x80000000 (+ *pte5* 4)))
       (pte-w1-hi (ldb (byte 16 16) pte-w1-ea))
       (pte-w1-lo (ldb (byte 16 0) pte-w1-ea))
       (prog
        `(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (li 4 #x4000) (stw 4 4 3)
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)

          ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/usb/oh1" 4F483130h) @ 00006000h ===
          (lis 15 #x8000) (ori 15 15 #x6000)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
          (lis 6 #x4F48) (ori 6 6 #x3130)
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
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 7) (bne fail)
          (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 7) (bne fail)

          ;; === Round 2: IOS_IOCTL (cmd=6, fd=7, ioctl=01h OHCI1 probe) @ 00006040h ===
          (lis 16 #x8000) (ori 16 16 #x6040)
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 7) (li 8 #x08) (stwbrx 6 16 8)
          (li 6 1) (li 8 #x0C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
          (lis 6 #x0000) (ori 6 6 #x6480)
          (li 8 #x18) (stwbrx 6 16 8)
          (li 6 12) (li 8 #x1C) (stwbrx 6 16 8)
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
          (lis 17 #x8000) (ori 17 17 #x6480)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
          (li 8 #x00) (lwbrx 7 17 8) (cmpwi 7 #x10) (bne fail)
          (li 8 #x04) (lwbrx 7 17 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 17 8) (cmpwi 7 #x02) (bne fail)

          ;; === Round 3: IOS_CLOSE (cmd=2, fd=7) @ 00006080h ===
          (lis 18 #x8000) (ori 18 18 #x6080)
          (li 6 2) (li 8 #x00) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
          (li 6 7) (li 8 #x08) (stwbrx 6 18 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6080)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r3
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r3)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 18 #x8000) (ori 18 18 #x6080)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 0) (bne fail)
          (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Round 4: IOS_OPEN (cmd=1, tag="/dev/sdio/slot1" 53443130h) @ 000060C0h ===
          (lis 19 #x8000) (ori 19 19 #x60C0)
          (li 6 1) (li 8 #x00) (stwbrx 6 19 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 19 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 19 8)
          (lis 6 #x5344) (ori 6 6 #x3130)
          (li 8 #x0C) (stwbrx 6 19 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x60C0)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r4
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r4)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 19 #x8000) (ori 19 19 #x60C0)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 19 8) (cmpwi 7 6) (bne fail)
          (li 8 #x08) (lwbrx 7 19 8) (cmpwi 7 6) (bne fail)

          ;; === Round 5: IOS_IOCTL (cmd=6, fd=6, ioctl=02h SDHC1 probe) @ 00006100h ===
          (lis 20 #x8000) (ori 20 20 #x6100)
          (li 6 6) (li 8 #x00) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 20 8)
          (li 6 6) (li 8 #x08) (stwbrx 6 20 8)
          (li 6 2) (li 8 #x0C) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x10) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x14) (stwbrx 6 20 8)
          (lis 6 #x0000) (ori 6 6 #x6490)
          (li 8 #x18) (stwbrx 6 20 8)
          (li 6 12) (li 8 #x1C) (stwbrx 6 20 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6100)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r5
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r5)
          (lis 3 #xCD00)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 20 #x8000) (ori 20 20 #x6100)
          (lis 21 #x8000) (ori 21 21 #x6490)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6100) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 20 8) (cmpwi 7 0) (bne fail)
          (li 8 #x00) (lwbrx 7 21 8) (lis 9 #x0100) (ori 9 9 #x32B2) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 21 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 21 8) (lis 9 #x000E) (ori 9 9 #x0103) (cmpw 7 9) (bne fail)

          ;; === Round 6: IOS_CLOSE (cmd=2, fd=6) @ 00006140h ===
          (lis 22 #x8000) (ori 22 22 #x6140)
          (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 6) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
          (lis 6 #x0000) (ori 6 6 #x6140)
          (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r6
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0) (beq wait_r6)
          (lis 5 #x8000) (ori 5 5 #x4000)
          (lis 14 #x8000) (ori 14 14 #x5000)
          (lis 22 #x8000) (ori 22 22 #x6140)
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6140) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 6) (bne fail)
          (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

          ;; === Live Broadway FPU (#x800) + Program (#x700) + ISI (#x400) + tlbie Remap ===
          ;; Disable MSR.EE during exception/MMU recovery sequence.
          (mfmsr 4) (xori 4 4 #x8000) (mtmsr 4)
          (lis 12 #x8000) (ori 12 12 #x5100)
          ;; 1. FPU Unavailable (#x800): clear MSR.FP, execute fadd 1 2 3 (2.0 + 3.0 = 5.0d)
          (lfd 2 #x30 12)                   ; f2 = 2.0d
          (lfd 3 #x38 12)                   ; f3 = 3.0d
          (mfmsr 4) (xori 4 4 #x2000) (mtmsr 4) ; clear MSR.FP
          (fadd 1 2 3)                      ; traps to #x800, lazy-enables FP, re-executes!
          (stfd 1 #x28 12)                  ; store f1 = 5.0d (40140000_00000000h)
          ;; 2. Program Trap (#x700): twi 31, 0, 0
          (twi 31 0 0)                      ; SRR1 has 00020000h; handler advances SRR0 += 4
          ;; 3. ISI No-Execute Segment (#x400): SR6.N=1, EA 60000000h
          (lis 4 #x1000) (ori 4 4 #x0106)
          (mtsr 6 4)                        ; SR6: T=0, N=1, VSID=000106h
          (lis 4 #x6000)
          (mtctr 4)
          (bctrl)                           ; fetch EA 60000000h -> ISI #x400 (returns via LR)
          ;; 4. Hashed Page Table live tlbie remap (SDR1=00100000h, SR5)
          (lis 4 #x0010) (mtspr 25 4)       ; SDR1 = 00100000h (HTABMASK = 0)
          (li 4 #x0105) (mtsr 5 4)          ; SR5: T=0, Ks=0, Kp=0, N=0, VSID=000105h
          (lis 4 #x5000) (ori 4 4 #x2000)
          (lwz 7 0 4)                       ; read PA 00042000h -> AAAA0271h
          (stw 7 #x1C 12)                   ; pte_before
          (lis 6 ,pte-w1-hi) (ori 6 6 ,pte-w1-lo)
          (lis 7 #x0004) (ori 7 7 #x3002)
          (stw 7 0 6)                       ; remap PTE word 1 -> PA 00043000h (RW)
          (tlbie 4)
          (sync)
          (isync)
          (lwz 7 0 4)                       ; read PA 00043000h -> 71B10271h
          (stw 7 #x20 12)                   ; pte_after

          ;; === Final On-CPU Verification ===
          (lwz 7 #x00 12) (cmpwi 7 1) (bne fail) ; fpu_cnt == 1
          (lwz 7 #x04 12) (li 9 #x0032) (cmpw 7 9) (bne fail) ; fpu_srr1
          (lwz 7 #x28 12) (lis 9 #x4014) (cmpw 7 9) (bne fail) ; fpu_hi (5.0d)
          (lwz 7 #x2C 12) (cmpwi 7 0) (bne fail) ; fpu_lo
          (lwz 7 #x08 12) (cmpwi 7 1) (bne fail) ; pgm_cnt == 1
          (lwz 7 #x0C 12) (lis 9 #x0002) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; pgm_srr1
          (lwz 7 #x10 12) (cmpwi 7 1) (bne fail) ; isi_cnt == 1
          (lwz 7 #x14 12) (lis 9 #x6000) (cmpw 7 9) (bne fail) ; isi_srr0
          (lwz 7 #x18 12) (lis 9 #x1000) (ori 9 9 #x2032) (cmpw 7 9) (bne fail) ; isi_srr1
          (lwz 7 #x1C 12) (lis 9 #xAAAA) (ori 9 9 #x0271) (cmpw 7 9) (bne fail) ; pte_before
          (lwz 7 #x20 12) (lis 9 #x71B1) (ori 9 9 #x0271) (cmpw 7 9) (bne fail) ; pte_after
          ;; Stamp pass verify = 600D0271h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0271)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0271)
          (stw 9 #x10 5)
          spin
          (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Starlet init -> 6-round OH1/SD1 IPC -> Broadway exc/tlbie.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 49152 4)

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
(format t "round2-ohci1: cmd ~D fd ~D ioctl ~2,'0X rev ~8,'0X ctrl ~8,'0X rha ~8,'0X result ~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006480)
        (mem1-read32-le #x00006484)
        (mem1-read32-le #x00006488)
        (mem1-read32-le #x00006044))
(format t "round3-close: cmd ~D fd ~D result ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084))
(format t "round4-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem1-read32-le #x000060C0)
        (mem1-read32-le #x000060CC)
        (mem1-read32-le #x000060C8)
        (mem1-read32-le #x000060C4))
(format t "round5-sdhc1: cmd ~D fd ~D ioctl ~2,'0X caps ~8,'0X ver ~8,'0X clk ~8,'0X result ~D~%"
        (mem1-read32-le #x00006100)
        (mem1-read32-le #x00006108)
        (mem1-read32-le #x0000610C)
        (mem1-read32-le #x00006490)
        (mem1-read32-le #x00006494)
        (mem1-read32-le #x00006498)
        (mem1-read32-le #x00006104))
(format t "round6-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006140)
        (mem1-read32-le #x00006148)
        (mem1-read32-le #x00006144)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000501C))
(format t "fpu: cnt ~D srr1 ~8,'0X f1 ~8,'0X~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x0000512C))
(format t "pgm: cnt ~D srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x0000510C))
(format t "isi: cnt ~D srr0 ~8,'0X srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118))
(format t "tlbie: before ~8,'0X after ~8,'0X~%"
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120))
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
