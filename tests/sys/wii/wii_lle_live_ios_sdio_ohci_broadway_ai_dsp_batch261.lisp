;;;; wii_lle_live_ios_sdio_ohci_broadway_ai_dsp_batch261.lisp - Wii LLE Batch 261:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/sdio/slot0 (fd=6) & /dev/usb/oh0 (fd=7)
;;;; 6-Round IPC Server (SDHC0 0D070000h CMD17 DMA + HW SHA-1 0D030000h +
;;;; OHCI0 0D050000h Root Hub Status) + Broadway DSP ARAM DMA Round-Trip +
;;;; AI Audio Control/Volume/IT + SI + EXI Verification.
;;;;
;;;;   6-round IOS-style IPC workflow running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/sdio/slot0" 53443030h) @ 00006000h
;;;;                -> Starlet assigns fd=6, writes result=6, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=6, ioctl=07h SDIO_ReadBlock,
;;;;                out_ptr=00006200h, out_len=64) @ 00006040h
;;;;                -> Starlet triggers Hollywood SDHC0 (0D070000h) CMD17 SDMA read
;;;;                   of seeded SD card block 0 into MEM1[6200h], computes HW SHA-1
;;;;                   (0D030000h) over the 64-byte SD block header, writes H0 to
;;;;                   MEM1[4020h] and H0..H4 to MEM1[5040h..5050h], W1C acks SDHC0/SHA
;;;;                   IRQs, sets result=64, replies 00006040h via Y1.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=6) @ 00006080h
;;;;                -> Starlet closes fd=6, clears fd_open=0, sets result=0, replies 00006080h.
;;;;     - Round 4: IOS_OPEN (cmd=1, tag="/dev/usb/oh0" 4F483030h) @ 000060C0h
;;;;                -> Starlet assigns fd=7, writes result=7, replies 000060C0h via Y1.
;;;;     - Round 5: IOS_IOCTL (cmd=6, fd=7, ioctl=01h OH0_GetRootHubStatus,
;;;;                out_ptr=00006480h, out_len=12) @ 00006100h
;;;;                -> Starlet reads Hollywood OHCI0 (0D050000h) HcRevision/HcControl/
;;;;                   HcRhDescriptorA into MEM1[6480h..6488h], sets result=0,
;;;;                   replies 00006100h via Y1.
;;;;     - Round 6: IOS_CLOSE (cmd=2, fd=7) @ 00006140h
;;;;                -> Starlet closes fd=7, clears fd_open=0, sets result=0, replies 00006140h.
;;;;   Broadway verifies all 6 IPC rounds, SDHC0 block 0 payload & SHA-1 H0,
;;;;   OHCI0 register readbacks, then executes a live DSP ARAM DMA round-trip
;;;;   (MEM1[5200h] -> ARAM[0000h] -> MEM1[5240h], 32B) and AI/SI/EXI register
;;;;   readback verification into MEM1[5100h..512Ch], stamping verify = 600D0261h.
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox (LE except verify BE)
;;;     +00h: reply_ptr    (last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done     (Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count  (Broadway #x500 IRQ handler increments)
;;;     +10h: verify       (Broadway main writes BE 600D0261h pass / DEAD0261h fail)
;;;     +20h: sha1_h0      (Starlet writes HW SHA-1 H0 of 64B SD block 0 header)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070261h)     +24h: sdhc_int
;;;     +04h: rst_post     (FFFFFFFFh)     +28h: sdhc_irq
;;;     +08h: ahbprot_pre  (00000000h)     +2Ch: sha_irq
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +34h: out_len (64)
;;;     +10h: open_count   (2)             +38h: out_ptr (00006200h)
;;;     +14h: ioctl_count  (2)             +40h..+50h: sha1_h0..h4
;;;     +18h: close_count  (2)             +60h: sdhc_caps
;;;     +1Ch: fd_open      (0)             +64h: sdhc_clk
;;;     +20h: last_cmd     (2)             +68h: sdhc_addr_post
;;;   00005100h: Broadway DSP/ARAM/AI/SI/EXI readback buffer (BE)
;;;     +00h: (AR_SIZE << 16) | AR_MODE    = 00630001h
;;;     +04h: AR_REFRESH                   = 00000123h
;;;     +08h: AI AICR                      = 00000052h
;;;     +0Ch: AI AIVR                      = 0000AB12h
;;;     +10h: AI AIIT                      = 00001234h
;;;     +14h: SI SIPOLL                    = 00F70200h
;;;     +18h: SI SIEXILK                   = 12345678h
;;;     +1Ch: EXI ch0 CSR                  = 00000040h
;;;     +20h: EXI ch0 MAR                  = 00002000h
;;;     +24h: EXI ch0 LENGTH               = 00000080h
;;;     +28h: EXI ch1 CSR                  = 00000020h
;;;     +2Ch: EXI ch1 MAR                  = 00003000h
;;;   00005200h: DSP ARAM DMA source (32B, 8 BE words)
;;;   00005240h: DSP ARAM DMA round-trip destination (32B, 8 BE words)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/sdio/slot0" (LE)
;;;   00006040h: Round 2 IOS_IOCTL SDIO_ReadBlock (LE)
;;;   00006080h: Round 3 IOS_CLOSE fd=6 (LE)
;;;   000060C0h: Round 4 IOS_OPEN  "/dev/usb/oh0" (LE)
;;;   00006100h: Round 5 IOS_IOCTL OH0_GetRootHubStatus (LE)
;;;   00006140h: Round 6 IOS_CLOSE fd=7 (LE)
;;;   00006200h: SDHC0 CMD17 DMA output buffer (512B, 128 BE words)
;;;   00006480h: OHCI0 register snapshot (LE: HcRevision, HcControl, HcRhDescriptorA)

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

;; Clear MEM1 mailbox (4000h), telemetry (5000h), peripheral readback (5100h),
;; ARAM DMA buffers (5200h..527Fh), and IPC/SD/OHCI buffers (6000h..64FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005200 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Seed 32-byte DSP ARAM DMA source pattern at PA 00005200h (BE).
(write-ppc-words
 #x00005200
 '(#x11223344 #x55667788 #x99AABBCC #xDDEEFF00
   #xCAFEBABE #x01234567 #x89ABCDEF #xA5A50261))

;; Scrub HW SHA state so Starlet must hash the live SDHC0 DMA payload.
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

;; 2. Install Starlet mini-IOS /dev/sdio/slot0 + /dev/usb/oh0 IRQ handler @ SRAM 080h..2FFh.
;;    Handles:
;;      cmd=1 (IOS_OPEN):  53443030h -> fd=6, 4F483030h -> fd=7
;;      cmd=6 (IOS_IOCTL): fd=6 ioctl=07h -> SDHC0 0D070000h CMD17 block 0 + HW SHA-1 0D030000h
;;                         fd=7 ioctl=01h -> OHCI0 0D050000h HcRevision/HcControl/HcRhDescriptorA
;;      cmd=2 (IOS_CLOSE): closes active fd_open
(let ((irq-words
       '(#xE59FA238 #xE59F7238 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A000014 #xE3510002 #x0A000071 #xEA00007B #xE598200C #xE59F320C #xE1520003 #x0A000003
         #xE59F3204 #xE1520003 #x0A000002 #xEA000073 #xE3A02006 #xEA000000 #xE3A02007 #xE5882008
         #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00006B #xE5982008 #xE3520006
         #x0A000002 #xE3520007 #x0A000048 #xEA000063 #xE598200C #xE3520007 #x1A000060 #xE5986018
         #xE5876038 #xE598301C #xE5873034 #xE59F419C #xE5942040 #xE5872060 #xE59F2194 #xE584202C
         #xE594202C #xE5872064 #xE3A02003 #xE5842034 #xE5842038 #xE5846000 #xE59F2178 #xE5842004
         #xE3A02000 #xE5842008 #xE59F216C #xE584200C #xE5942000 #xE5872068 #xE5942030 #xE5872024
         #xE59A2038 #xE5872028 #xE3A02003 #xE5842030 #xE3A02080 #xE58A2038 #xE58A2030 #xE59FC13C
         #xE59F213C #xE58C2008 #xE59F2138 #xE58C200C #xE59F2134 #xE58C2010 #xE59F2130 #xE58C2014
         #xE59F212C #xE58C2018 #xE58C6004 #xE3A024C0 #xE58C2000 #xE59A2038 #xE587202C #xE59F4114
         #xE59C2008 #xE5842000 #xE5872040 #xE59C200C #xE5872044 #xE59C2010 #xE5872048 #xE59C2014
         #xE587204C #xE59C2018 #xE5872050 #xE3A02008 #xE58A2038 #xE58A2030 #xE3A02040 #xE5882004
         #xE5972014 #xE2822001 #xE5872014 #xEA00001D #xE598200C #xE3520001 #x1A000018 #xE5986018
         #xE59F40B4 #xE5942000 #xE5862000 #xE5942004 #xE5862004 #xE5942048 #xE5862008 #xE3A02000
         #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C #xE5982008 #xE597301C #xE1520003
         #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA000001
         #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004
         #x0D800000 #x00005000 #x53443030 #x4F483030 #x0D070000 #x000E0101 #x00010200 #x11200011
         #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE #x10325476 #xC3D2E1F0 #x00004020 #x0D050000))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh:
;;    Write ios_boot marker (B0070261h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070261))
      (off #x380))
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
(let ((prog
       '(;; Enable MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)
         (li 4 #x4000) (stw 4 4 3)
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)

         ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/sdio/slot0" 53443030h) @ 00006000h ===
         (lis 15 #x8000) (ori 15 15 #x6000)
         (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
         (lis 6 #x5344) (ori 6 6 #x3030)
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
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 6) (bne fail)
         (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 6) (bne fail)

         ;; === Round 2: IOS_IOCTL (cmd=6, fd=6, ioctl=07h SDIO_ReadBlock) @ 00006040h ===
         (lis 16 #x8000) (ori 16 16 #x6040)
         (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
         (li 6 6) (li 8 #x08) (stwbrx 6 16 8)
         (li 6 #x07) (li 8 #x0C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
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
         (lwz 7 #x00 17) (lis 9 #x5344) (ori 9 9 #x3000) (cmpw 7 9) (bne fail)
         (lwz 7 #x0C 17) (lis 9 #x5344) (ori 9 9 #x3003) (cmpw 7 9) (bne fail)
         (lwz 7 #x3C 17) (lis 9 #x5344) (ori 9 9 #x300F) (cmpw 7 9) (bne fail)
         (lwz 7 #x1FC 17) (lis 9 #x5344) (ori 9 9 #x307F) (cmpw 7 9) (bne fail)
         (li 8 #x20) (lwbrx 7 5 8)
         (lis 9 #x96B2) (ori 9 9 #xEAA4) (cmpw 7 9) (bne fail)

         ;; === Round 3: IOS_CLOSE (cmd=2, fd=6) @ 00006080h ===
         (lis 18 #x8000) (ori 18 18 #x6080)
         (li 6 2) (li 8 #x00) (stwbrx 6 18 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
         (li 6 6) (li 8 #x08) (stwbrx 6 18 8)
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

         ;; === Round 4: IOS_OPEN (cmd=1, tag="/dev/usb/oh0" 4F483030h) @ 000060C0h ===
         (lis 19 #x8000) (ori 19 19 #x60C0)
         (li 6 1) (li 8 #x00) (stwbrx 6 19 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 19 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 19 8)
         (lis 6 #x4F48) (ori 6 6 #x3030)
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
         (li 8 #x04) (lwbrx 7 19 8) (cmpwi 7 7) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (cmpwi 7 7) (bne fail)

         ;; === Round 5: IOS_IOCTL (cmd=6, fd=7, ioctl=01h OH0_GetRootHubStatus) @ 00006100h ===
         (lis 20 #x8000) (ori 20 20 #x6100)
         (li 6 6) (li 8 #x00) (stwbrx 6 20 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 20 8)
         (li 6 7) (li 8 #x08) (stwbrx 6 20 8)
         (li 6 1) (li 8 #x0C) (stwbrx 6 20 8)
         (li 6 0) (li 8 #x10) (stwbrx 6 20 8)
         (li 6 0) (li 8 #x14) (stwbrx 6 20 8)
         (lis 6 #x0000) (ori 6 6 #x6480)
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
         (lis 21 #x8000) (ori 21 21 #x6480)
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #x6100) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 20 8) (cmpwi 7 0) (bne fail)
         (li 8 #x00) (lwbrx 7 21 8) (cmpwi 7 #x10) (bne fail)
         (li 8 #x04) (lwbrx 7 21 8) (cmpwi 7 0) (bne fail)
         (li 8 #x08) (lwbrx 7 21 8) (cmpwi 7 #x02) (bne fail)

         ;; === Round 6: IOS_CLOSE (cmd=2, fd=7) @ 00006140h ===
         (lis 22 #x8000) (ori 22 22 #x6140)
         (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
         (li 6 7) (li 8 #x08) (stwbrx 6 22 8)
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

         ;; === Live Broadway DSP ARAM DMA + AI + SI + EXI Verification ===
         ;; r11 = readback buffer EA (80005100h)
         (lis 11 #x8000) (ori 11 11 #x5100)
         ;; --- DSP / ARAM registers & DMA round-trip (CC005000h, 16-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x5000)
         (li 4 #x0063) (sth 4 #x12 12)    ; AR_SIZE = 0063h
         (li 4 #x0123) (sth 4 #x1A 12)    ; AR_REFRESH = 0123h
         (lhz 6 #x12 12)
         (lhz 7 #x16 12)
         (slwi 6 6 16) (or 6 6 7)
         (stw 6 #x00 11)                  ; [5100h] = 00630001h
         (lhz 7 #x1A 12)
         (stw 7 #x04 11)                  ; [5104h] = 00000123h
         ;; ARAM DMA #1: MEM1 (00005200h) -> ARAM (00000000h), 32 bytes
         (li 4 0)
         (sth 4 #x20 12)
         (li 4 #x5200) (sth 4 #x22 12)
         (li 4 0)
         (sth 4 #x24 12)
         (sth 4 #x26 12)
         (sth 4 #x28 12)
         (li 4 #x0020) (sth 4 #x2A 12)
         ;; ARAM DMA #2: ARAM (00000000h) -> MEM1 (00005240h), 32 bytes
         (li 4 0)
         (sth 4 #x20 12)
         (li 4 #x5240) (sth 4 #x22 12)
         (li 4 0)
         (sth 4 #x24 12)
         (sth 4 #x26 12)
         (li 4 0) (ori 4 4 #x8000)
         (sth 4 #x28 12)
         (li 4 #x0020) (sth 4 #x2A 12)
         ;; --- AI registers (CC006C00h, 32-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x6C00)
         (li 4 #x0052) (stw 4 #x00 12)    ; AICR = 00000052h
         (lwz 7 #x00 12) (stw 7 #x08 11)
         (li 4 0) (ori 4 4 #xAB12)
         (stw 4 #x04 12)                  ; AIVR = 0000AB12h
         (lwz 7 #x04 12) (stw 7 #x0C 11)
         (li 4 #x1234) (stw 4 #x0C 12)    ; AIIT = 00001234h
         (lwz 7 #x0C 12) (stw 7 #x10 11)
         ;; --- SI registers (CC006400h, 32-bit) ---
         (lis 12 #xCC00) (ori 12 12 #x6400)
         (lis 4 #x00F7) (ori 4 4 #x0200)
         (stw 4 #x30 12)                  ; SIPOLL = 00F70200h
         (lwz 7 #x30 12) (stw 7 #x14 11)
         (lis 4 #x1234) (ori 4 4 #x5678)
         (stw 4 #x3C 12)                  ; SIEXILK = 12345678h
         (lwz 7 #x3C 12) (stw 7 #x18 11)
         ;; --- EXI registers (CC006800h, 32-bit, ch0 & ch1) ---
         (lis 12 #xCC00) (ori 12 12 #x6800)
         (li 4 #x0040) (stw 4 #x00 12)
         (lwz 7 #x00 12) (stw 7 #x1C 11)
         (li 4 #x2000) (stw 4 #x04 12)
         (lwz 7 #x04 12) (stw 7 #x20 11)
         (li 4 #x0080) (stw 4 #x08 12)
         (lwz 7 #x08 12) (stw 7 #x24 11)
         (li 4 #x0020) (stw 4 #x14 12)
         (lwz 7 #x14 12) (stw 7 #x28 11)
         (li 4 #x3000) (stw 4 #x18 12)
         (lwz 7 #x18 12) (stw 7 #x2C 11)
         ;; Verify all 8 ARAM DMA round-tripped words match source
         (lis 12 #x8000) (ori 12 12 #x5200)
         (lwz 7 #x40 12) (lis 9 #x1122) (ori 9 9 #x3344) (cmpw 7 9) (bne fail)
         (lwz 7 #x44 12) (lis 9 #x5566) (ori 9 9 #x7788) (cmpw 7 9) (bne fail)
         (lwz 7 #x48 12) (lis 9 #x99AA) (ori 9 9 #xBBCC) (cmpw 7 9) (bne fail)
         (lwz 7 #x4C 12) (lis 9 #xDDEE) (ori 9 9 #xFF00) (cmpw 7 9) (bne fail)
         (lwz 7 #x50 12) (lis 9 #xCAFE) (ori 9 9 #xBABE) (cmpw 7 9) (bne fail)
         (lwz 7 #x54 12) (lis 9 #x0123) (ori 9 9 #x4567) (cmpw 7 9) (bne fail)
         (lwz 7 #x58 12) (lis 9 #x89AB) (ori 9 9 #xCDEF) (cmpw 7 9) (bne fail)
         (lwz 7 #x5C 12) (lis 9 #xA5A5) (ori 9 9 #x0261) (cmpw 7 9) (bne fail)
         ;; Verify AI/SI/EXI readbacks
         (lwz 7 #x08 11) (cmpwi 7 #x0052) (bne fail)
         (lwz 7 #x0C 11) (li 9 0) (ori 9 9 #xAB12) (cmpw 7 9) (bne fail)
         (lwz 7 #x10 11) (cmpwi 7 #x1234) (bne fail)
         (lwz 7 #x14 11) (lis 9 #x00F7) (ori 9 9 #x0200) (cmpw 7 9) (bne fail)
         (lwz 7 #x18 11) (lis 9 #x1234) (ori 9 9 #x5678) (cmpw 7 9) (bne fail)
         (lwz 7 #x1C 11) (cmpwi 7 #x0040) (bne fail)
         (lwz 7 #x20 11) (cmpwi 7 #x2000) (bne fail)
         (lwz 7 #x24 11) (cmpwi 7 #x0080) (bne fail)
         (lwz 7 #x28 11) (cmpwi 7 #x0020) (bne fail)
         (lwz 7 #x2C 11) (cmpwi 7 #x3000) (bne fail)
         ;; Stamp pass verify = 600D0261h (BE) into MEM1[4010h]
         (lis 9 #x600D) (ori 9 9 #x0261)
         (stw 9 #x10 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0261)
         (stw 9 #x10 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Starlet init -> 6-round SDIO/OHCI IPC -> Broadway ARAM/AI/SI/EXI.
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
(format t "round2-sdio: cmd ~D fd ~D ioctl ~2,'0X caps ~8,'0X clk ~8,'0X int ~8,'0X irq ~8,'0X addr ~8,'0X result ~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00005060)
        (mem1-read32-le #x00005064)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x00005068)
        (mem1-read32-le #x00006044))
(format t "round2-sd-hdr: ~8,'0X ~8,'0X ~8,'0X ~8,'0X tail ~8,'0X~%"
        (sys.gc::gc-read32 #x00006200)
        (sys.gc::gc-read32 #x00006204)
        (sys.gc::gc-read32 #x00006208)
        (sys.gc::gc-read32 #x0000620C)
        (sys.gc::gc-read32 #x0000623C))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "round3-close: cmd ~D fd ~D result ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084))
(format t "round4-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem1-read32-le #x000060C0)
        (mem1-read32-le #x000060CC)
        (mem1-read32-le #x000060C8)
        (mem1-read32-le #x000060C4))
(format t "round5-ohci0: cmd ~D fd ~D ioctl ~2,'0X rev ~8,'0X ctrl ~8,'0X rha ~8,'0X result ~D~%"
        (mem1-read32-le #x00006100)
        (mem1-read32-le #x00006108)
        (mem1-read32-le #x0000610C)
        (mem1-read32-le #x00006480)
        (mem1-read32-le #x00006484)
        (mem1-read32-le #x00006488)
        (mem1-read32-le #x00006104))
(format t "round6-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006140)
        (mem1-read32-le #x00006148)
        (mem1-read32-le #x00006144)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000501C))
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
