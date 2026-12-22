;;;; wii_lle_live_ios_alarm_thumb_bway_dbat_ipc_batch272.lisp - Wii LLE Batch 272:
;;;; Live Dual-CPU Starlet Mini-IOS + HW_ALARM Timer IRQ (0D800014h, bit 0) +
;;;; Starlet Thumb-1 Helper (BLX/BX) + Starlet CP15 Domain Check (DACR c3) +
;;;; Broadway DBAT3 High-MEM2 Remap (EA A0000000h->PA 10000000h, 128 KiB, WIMG=0010) & IPC.
;;;;
;;;;   Starlet ARM926EJ-S:
;;;;     - Writes ios_boot (B0070272h), checks CP15 DACR (c3 = 00000001h client domain 0),
;;;;       enables HW_IPC_ARMCTRL.IY1 and HW_ARMIRQMASK = IPC (bit 30) | TIMER (bit 0),
;;;;       arms HW_ALARM = HW_TIMER + 2, unmasks CPSR IRQ (0x53), releases Broadway via
;;;;       HW_RESETS BEFORE unlocking HW_AHBPROT, and enters WFI.
;;;;     - HW_ALARM IRQ (bit 0): increments alarm_cnt at MEM1[5000h] and W1C acks BOTH
;;;;       HW_ARMIRQFLAG (bit 0) and HW_PPCIRQFLAG (bit 0).
;;;;     - 3-round Mini-IOS IPC server (MEM1 structs at 6000h/6040h/6080h):
;;;;         Round 1: IOS_OPEN (cmd=1, tag="ALRM" 414C524Dh) -> fd=9, result=9
;;;;         Round 2: IOS_IOCTL (cmd=6, fd=9, ioctl=42h, arg=1234h, out=6480h)
;;;;                  -> BLX to Thumb-1 helper @ SRAM 200h (0D400201h):
;;;;                     r0 = ((arg + 272h) ^ 5A5Ah) = 00004EFCh, BX LR back to ARM.
;;;;                  -> Saves Thumb-1 return LR (FFFF013Ch) to MEM1[502Ch],
;;;;                     writes 00004EFCh (LE) to MEM1[6480h] AND MEM2[10010000h].
;;;;         Round 3: IOS_CLOSE (cmd=2, fd=9) -> fd_open=0, result=0
;;;;
;;;;   Broadway PPC32:
;;;;     - Drives all 3 IPC rounds and verifies every reply struct.
;;;;     - Verifies alarm_cnt >= 1 in MEM1[5000h].
;;;;     - Configures DBAT3 (DBAT3U=A0000002h, DBAT3L=10000012h: 128 KiB, WIMG=0010, PP=RW)
;;;;       mapping EA A0000000h..A001FFFFh -> MEM2 PA 10000000h..1001FFFFh (standard
;;;;       PowerPC 128 KiB BAT granularity, so PA 10010000h is EA A0010000h).
;;;;     - Reads Starlet's Thumb-1 result via BOTH MEM1[6480h] AND DBAT3 EA A0010000h,
;;;;       writes Broadway reply token DBA70272h via EA A0010004h (checked in MEM2[10010004h]),
;;;;       and stamps verify = 600D0272h into MEM1[4010h].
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
;;;   00004000h: IPC mailbox
;;;     +00h: reply_ptr       (LE, last HW_IPC_ARMMSG saved by Broadway #x500 handler)
;;;     +04h: ipc_done        (LE)
;;;     +08h: round_count     (LE)
;;;     +10h: verify          (BE, 600D0272h pass / DEAD0272h fail)
;;;     +14h: bway_thumb_mem1 (BE, read from MEM1[6480h])
;;;     +18h: bway_thumb_dbat (BE, read from DBAT3 EA A0010000h)
;;;     +1Ch: bway_alarm_cnt  (BE, alarm_cnt observed by Broadway)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: alarm_cnt       (>= 1)        +1Ch: close_count  (1)
;;;     +04h: ios_boot        (B0070272h)   +20h: fd_open      (0)
;;;     +08h: rst_post        (FFFFFFFFh)   +24h: last_cmd     (2)
;;;     +0Ch: ahbprot_pre     (00000000h)   +28h: alarm_val    (00000002h)
;;;     +10h: ahbprot_post    (FFFFFFFFh)   +2Ch: thumb_lr     (FFFF013Ch)
;;;     +14h: open_count      (1)           +30h: cp15_dacr    (00000001h)
;;;     +18h: ioctl_count     (1)
;;;   00006000h: Round 1 IOS_OPEN  "ALRM" (LE)
;;;   00006040h: Round 2 IOS_IOCTL ioctl=42h, arg=1234h (LE)
;;;   00006080h: Round 3 IOS_CLOSE fd=9 (LE)
;;;   00006480h: Thumb-1 result in MEM1 (LE: 00004EFCh)
;;; Shared MEM2 layout (via DBAT3 EA A0010000h -> PA 10010000h):
;;;   10010000h: Thumb-1 result written by Starlet (LE: 00004EFCh)
;;;   10010004h: Broadway reply token via DBAT3 (BE: DBA70272h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), IPC/out (6000h..64FFh), and MEM2 target.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(sys.gc::gc-write32 #x10010000 0)
(sys.gc::gc-write32 #x10010004 0)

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

;; 2. Install Starlet IRQ handler @ SRAM 080h..1D3h:
;;    - Bit 0 (HW_IRQ_TIMER): alarm_cnt++ in MEM1[5000h], W1C HW_ARMIRQFLAG & HW_PPCIRQFLAG bit 0.
;;    - Bit 30 (HW_IRQ_IPC):
;;        cmd=1 (IOS_OPEN, tag=414C524Dh "ALRM") -> fd=9
;;        cmd=6 (IOS_IOCTL, fd=9, ioctl=42h) -> BLX Thumb-1 @ 0D400201h, store to MEM1[6480h] & MEM2[10010000h]
;;        cmd=2 (IOS_CLOSE, fd=9) -> close fd_open=0
(let ((irq-words
       '(#xE59FA130 #xE59F7130 #xE59A9038 #xE3190001 #x0A000005 #xE5972000 #xE2822001 #xE5872000
         #xE3A04001 #xE58A4038 #xE58A4030 #xE3190101 #x0A00003F #xE59A8000 #xE5981000 #xE5871024
         #xE3510001 #x0A000004 #xE3510006 #x0A00000E #xE3510002 #x0A000024 #xEA000030 #xE598200C
         #xE59F30D8 #xE1520003 #x1A00002A #xE3A02009 #xE5882008 #xE5882004 #xE5872020 #xE5972014
         #xE2822001 #xE5872014 #xEA000024 #xE5982008 #xE3520009 #x1A00001F #xE598200C #xE3520042
         #x1A00001C #xE5980010 #xE59F1094 #xE59F2094 #xE59F4094 #xE1A0500E #xE12FFF34 #xE587E02C
         #xE1A0E005 #xE5986018 #xE5860000 #xE59F507C #xE5850000 #xE3A02000 #xE5882004 #xE5972018
         #xE2822001 #xE5872018 #xEA00000C #xE5982008 #xE5973020 #xE1520003 #x1A000006 #xE3A02000
         #xE5872020 #xE5882004 #xE597201C #xE2822001 #xE587201C #xEA000001 #xE3E02000 #xE5882004
         #xE58A8008 #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000
         #x414C524D #x00000272 #x00005A5A #x0D400201 #x10010000))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Thumb-1 helper @ SRAM 200h (entered at 0D400201h):
;;      ADDS R0, R0, R1  (1840h) ; R0 = arg + 0x272
;;      EORS R0, R2      (4050h) ; R0 = (arg + 0x272) ^ 0x5A5A
;;      BX   LR          (4770h) ; return to ARM caller
;;      NOP              (46C0h)
(starlet-sram-write32 #x200 #x40501840)
(starlet-sram-write32 #x204 #x46C04770)

;; 4. Install Starlet main @ SRAM 240h..2C3h:
;;    Write ios_boot (B0070272h), CP15 DACR (c3 = 00000001h), enable IPC + TIMER IRQs,
;;    arm HW_ALARM = HW_TIMER + 2, unmask CPSR (0x53), release Broadway via HW_RESETS
;;    BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(#xE59FA06C #xE59F706C #xE59F106C #xE5871004 #xE3A02001 #xEE032F10 #xEE133F10 #xE5873030
         #xE3A02010 #xE58A200C #xE59F2050 #xE58A203C #xE59A2010 #xE2822002 #xE58A2014 #xE5872028
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872008 #xE59A3064 #xE587300C #xE3E02000
         #xE58A2064 #xE59A3064 #xE5873010 #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070272
         #x40000001))
      (off #x240))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Broadway real-mode external interrupt handler @ physical 00000500h (MSR[DR]=0).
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

    ;; === Round 1: IOS_OPEN (cmd=1, tag="ALRM" 414C524Dh) @ 00006000h ===
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
    (lis 6 #x414C) (ori 6 6 #x524D)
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
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 9) (bne fail)
    (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 9) (bne fail)

    ;; === Round 2: IOS_IOCTL (cmd=6, fd=9, ioctl=42h, arg=1234h) @ 00006040h ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
    (li 6 9) (li 8 #x08) (stwbrx 6 16 8)
    (li 6 #x42) (li 8 #x0C) (stwbrx 6 16 8)
    (li 6 #x1234) (li 8 #x10) (stwbrx 6 16 8)
    (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
    (lis 6 #x0000) (ori 6 6 #x6480)
    (li 8 #x18) (stwbrx 6 16 8)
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
    (lis 17 #x8000) (ori 17 17 #x6480)
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (li 9 #x4EFC) (cmpw 7 9) (bne fail)
    (stw 7 #x14 5)                       ; bway_thumb_mem1

    ;; === Round 3: IOS_CLOSE (cmd=2, fd=9) @ 00006080h ===
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 6 2) (li 8 #x00) (stwbrx 6 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 18 8)
    (li 6 9) (li 8 #x08) (stwbrx 6 18 8)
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
    (li 8 #x20) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

    ;; === Wait for HW_ALARM IRQ (alarm_cnt >= 1 in MEM1[5000h]) ===
    wait_alarm
    (li 8 #x00) (lwbrx 7 14 8)
    (cmpwi 7 0) (beq wait_alarm)
    (stw 7 #x1C 5)                       ; bway_alarm_cnt

    ;; === Custom DBAT3 Remap: EA A0000000h..A001FFFFh -> PA 10000000h..1001FFFFh ===
    ;; (128 KiB, WIMG=0010, PP=2 RW, Vs=1)
    (lis 4 #xA000) (ori 4 4 #x0002)
    (mtspr 542 4)                        ; DBAT3U
    (lis 4 #x1000) (ori 4 4 #x0012)
    (mtspr 543 4)                        ; DBAT3L
    (sync)
    (isync)
    ;; Read Starlet's Thumb-1 result (PA 10010000h) through DBAT3 alias EA A0010000h
    (lis 19 #xA001)
    (li 8 #x00) (lwbrx 7 19 8)
    (stw 7 #x18 5)                       ; bway_thumb_dbat
    (li 9 #x4EFC) (cmpw 7 9) (bne fail)
    ;; Cross-check against MEM1[6480h] copy
    (lwz 6 #x14 5) (cmpw 7 6) (bne fail)
    ;; Write Broadway reply token DBA70272h through DBAT3 alias EA A0010004h
    (lis 6 #xDBA7) (ori 6 6 #x0272)
    (stw 6 #x04 19)
    ;; Stamp pass verify = 600D0272h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0272)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0272)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 7. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 49152 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X dacr ~8,'0X~%"
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005030))
(format t "alarm: val ~8,'0X cnt ~D bway-cnt ~D~%"
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x00005000)
        (sys.gc::gc-read32 #x0000401C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004))
(format t "round2-ioctl: cmd ~D fd ~D ioctl ~2,'0X arg ~8,'0X mem1 ~8,'0X mem2 ~8,'0X thumb-lr ~8,'0X result ~D~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006050)
        (mem1-read32-le #x00006480)
        (mem1-read32-le #x10010000)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00006044))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x00005020))
(format t "dbat3: bway-mem1 ~8,'0X bway-dbat ~8,'0X token ~8,'0X~%"
        (sys.gc::gc-read32 #x00004014)
        (sys.gc::gc-read32 #x00004018)
        (sys.gc::gc-read32 #x10010004))
(format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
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
