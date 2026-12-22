;;;; wii_lle_live_ios_stm_seeprom_gpio_timer_bway_dec_batch262.lisp - Wii LLE Batch 262:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/stm/immediate (fd=8) 3-Round IPC Server
;;;; (93C56 SEEPROM bit-bang via HW_GPIO + HW_GPIOB LED output + HW_TIMER) +
;;;; Broadway #x900 Decrementer IRQ + MEM2 Shared Verify.
;;;;
;;;;   3-round IOS-style IPC workflow running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/stm/immediate" 53544D30h) @ 00006000h
;;;;                -> Starlet assigns fd=8, writes result=8, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=8, ioctl=6001h STM_GetState,
;;;;                out_ptr=00006480h, out_len=16) @ 00006040h
;;;;                -> Starlet bit-bangs 93C56 SEEPROM words 0 & 1 via HW_GPIO
;;;;                   (0D8000E0h/E4h/E8h), toggles HW_GPIOB (0D8000C0h/C4h/C8h)
;;;;                   LED output bit (20h), reads/seeds/reads HW_TIMER (0D800010h),
;;;;                   writes SEEPROM words + GPIOB state + timer snapshot into BOTH
;;;;                   MEM2 (10008000h) AND MEM1 (00006480h), sets result=0, replies
;;;;                   00006040h via Y1.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=8) @ 00006080h
;;;;                -> Starlet closes fd=8, clears fd_open=0, sets result=0, replies 00006080h.
;;;;   Broadway installs both #x500 External IRQ (real-mode PA 00004000h) and #x900
;;;;   Decrementer IRQ (increments dec_cnt at PA 00004030h and reloads DEC=7FFFFFFFh),
;;;;   arms a short DEC countdown (40h), executes all 3 IPC rounds, verifies dec_cnt >= 1,
;;;;   verifies SEEPROM words & GPIOB & timer snapshot in BOTH MEM1[6480h] and
;;;;   MEM2[90008000h], and stamps verify = 600D0262h (BE) into MEM1[4010h].
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem-read32-le (pa)
  (logior (sys.gc::gc-read8 pa)
          (ash (sys.gc::gc-read8 (+ pa 1)) 8)
          (ash (sys.gc::gc-read8 (+ pa 2)) 16)
          (ash (sys.gc::gc-read8 (+ pa 3)) 24)))

;;; Shared MEM1 / MEM2 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & DEC telemetry
;;;     +00h: reply_ptr    (LE, last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done     (LE, Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count  (LE, Broadway #x500 IRQ handler increments)
;;;     +10h: verify       (BE, Broadway main writes 600D0262h pass / DEAD0262h fail)
;;;     +30h: dec_cnt      (BE, Broadway #x900 DEC IRQ handler increments)
;;;     +34h: dec_srr0     (BE, Broadway #x900 DEC IRQ handler saves SRR0)
;;;     +38h: dec_srr1     (BE, Broadway #x900 DEC IRQ handler saves SRR1)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070262h)     +18h: close_count (1)
;;;     +04h: rst_post     (FFFFFFFFh)     +1Ch: fd_open     (0)
;;;     +08h: ahbprot_pre  (00000000h)     +20h: last_cmd    (2)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +24h: timer_pre
;;;     +10h: open_count   (1)             +28h: timer_snap  (00001234h)
;;;     +14h: ioctl_count  (1)
;;;   00006000h: Round 1 IOS_OPEN  "/dev/stm/immediate" (tag 53544D30h, LE)
;;;   00006040h: Round 2 IOS_IOCTL fd=8, ioctl=6001h STM_GetState (LE)
;;;   00006080h: Round 3 IOS_CLOSE fd=8 (LE)
;;;   00006480h: MEM1 STM output snapshot (LE: seep0, seep1, gpiob_in, timer_snap)
;;;   10008000h: MEM2 STM output snapshot (LE: seep0, seep1, gpiob_in, timer_snap)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed synthetic 93C56 SEEPROM words 0 & 1.
(starlet-set-seeprom-word 0 #x5345)
(starlet-set-seeprom-word 1 #x0262)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), IPC/MEM1-out (6000h..64FFh), and MEM2 out (10008000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00006480 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) 0))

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

;; 2. Install Starlet straight-line mini-IOS /dev/stm/immediate IRQ handler @ SRAM 080h..24Ch (no BL).
;;    Handles:
;;      cmd=1 (IOS_OPEN):  tag 53544D30h -> fd=8, result=8
;;      cmd=6 (IOS_IOCTL): fd=8, ioctl=6001h (STM_GetState)
;;                         -> bit-bang 93C56 SEEPROM words 0 & 1 via HW_GPIO (0D8000E0h..E8h)
;;                         -> toggle HW_GPIOB LED bit 20h (0D8000C0h..C8h)
;;                         -> read/seed(1234h)/readback HW_TIMER (0D800010h)
;;                         -> write [seep0, seep1, gpiob_in, timer_snap] to MEM1[6480h] & MEM2[10008000h]
;;                         -> result=0
;;      cmd=2 (IOS_CLOSE): closes active fd_open, result=0
(let ((irq-words
       '(#xE59FA1AC #xE59F71AC #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000E #xE3510002 #x0A00004E #xEA000058 #xE598200C #xE59F3180 #xE1520003 #x1A000054
         #xE3A02008 #xE5882008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00004E
         #xE5982008 #xE3520008 #x1A000049 #xE598200C #xE59F3148 #xE1520003 #x1A000045 #xE59FC140
         #xE59F6140 #xE3A02C1C #xE58A20E4 #xE3A04000 #xE3A09000 #xE58A90E0 #xE3842C03 #xE3A0300A
         #xE3A09C04 #xE3120C02 #x13899C10 #xE58A90E0 #xE3899C08 #xE58A90E0 #xE3C99C08 #xE58A90E0
         #xE1A02082 #xE2533001 #x1AFFFFF4 #xE3A05000 #xE3A03010 #xE3A09C0C #xE58A90E0 #xE59AB0E8
         #xE1A05085 #xE31B0C20 #x13855001 #xE3A09C04 #xE58A90E0 #xE2533001 #x1AFFFFF5 #xE3A09000
         #xE58A90E0 #xE78C5104 #xE7865104 #xE2844001 #xE3540002 #xBAFFFFDD #xE3A02020 #xE58A20C4
         #xE58A20C0 #xE59A20C8 #xE58C2008 #xE5862008 #xE59A2010 #xE5872024 #xE59F208C #xE58A2010
         #xE59A2010 #xE58C200C #xE586200C #xE5872028 #xE3A02000 #xE5882004 #xE5972014 #xE2822001
         #xE5872014 #xEA00000C #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000 #xE587201C
         #xE5882004 #xE5972018 #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008
         #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30
         #x00006001 #x00006480 #x10008000 #x00001234))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh:
;;    Write ios_boot marker (B0070262h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070262))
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

;; 5. Broadway decrementer handler at physical 00000900h (real mode, MSR[DR]=0).
;;    Uses only r14/r15 so it never clobbers main or #x500 regs.
(write-ppc-words
 #x00000900
 (sys.gc::ppu-assemble
  '((li 14 #x4000)
    (lwz 15 #x30 14) (addi 15 15 1) (stw 15 #x30 14) ; dec_cnt++ @ PA 00004030h
    (mfspr 15 26) (stw 15 #x34 14)                   ; dec_srr0 = SRR0
    (mfspr 15 27) (stw 15 #x38 14)                   ; dec_srr1 = SRR1
    (lis 15 #x7FFF) (ori 15 15 #xFFFF)
    (mtspr 22 15)                                    ; reload DEC = 7FFFFFFFh (no re-fire)
    (rfi))
  #x900))

;; 6. Broadway main at physical 00010000h (EA 80010000h).
(let ((prog
       '(;; Arm short DEC countdown (40h) before enabling MSR.EE
         (li 4 #x40)
         (mtspr 22 4)
         ;; Enable MSR.EE (0x8000)
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
         ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
         (lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)
         (li 4 #x4000) (stw 4 4 3)
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)

         ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/stm/immediate" 53544D30h) @ 00006000h ===
         (lis 15 #x8000) (ori 15 15 #x6000)
         (li 6 1) (li 8 #x00) (stwbrx 6 15 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
         (li 6 0) (li 8 #x08) (stwbrx 6 15 8)
         (lis 6 #x5354) (ori 6 6 #x4D30)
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
         (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 8) (bne fail)
         (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 8) (bne fail)

         ;; === Round 2: IOS_IOCTL (cmd=6, fd=8, ioctl=6001h STM_GetState) @ 00006040h ===
         (lis 16 #x8000) (ori 16 16 #x6040)
         (li 6 6) (li 8 #x00) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
         (li 6 8) (li 8 #x08) (stwbrx 6 16 8)
         (li 6 #x6001) (li 8 #x0C) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x10) (stwbrx 6 16 8)
         (li 6 0) (li 8 #x14) (stwbrx 6 16 8)
         (lis 6 #x0000) (ori 6 6 #x6480)
         (li 8 #x18) (stwbrx 6 16 8)
         (li 6 16) (li 8 #x1C) (stwbrx 6 16 8)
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
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)

         ;; === Round 3: IOS_CLOSE (cmd=2, fd=8) @ 00006080h ===
         (lis 17 #x8000) (ori 17 17 #x6080)
         (li 6 2) (li 8 #x00) (stwbrx 6 17 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 17 8)
         (li 6 8) (li 8 #x08) (stwbrx 6 17 8)
         (li 6 0) (li 8 #x04) (stwbrx 6 5 8)
         (lis 6 #x0000) (ori 6 6 #x6080)
         (stw 6 0 3)
         (li 6 #x11) (stw 6 4 3)
         wait_r3
         (li 8 #x04) (lwbrx 7 5 8)
         (cmpwi 7 0) (beq wait_r3)
         (lis 5 #x8000) (ori 5 5 #x4000)
         (lis 14 #x8000) (ori 14 14 #x5000)
         (lis 17 #x8000) (ori 17 17 #x6080)
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
         (li 8 #x04) (lwbrx 7 17 8) (cmpwi 7 0) (bne fail)
         (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 3) (bne fail)
         (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

         ;; === Ensure Decrementer IRQ (#x900) fired at least once ===
         wait_dec
         (lwz 7 #x30 5)
         (cmpwi 7 0)
         (beq wait_dec)

         ;; === Verify SEEPROM words, GPIOB state, and HW_TIMER in BOTH MEM1[6480h] and MEM2[90008000h] ===
         (lis 18 #x8000) (ori 18 18 #x6480)
         (lis 19 #x9000) (ori 19 19 #x8000)
         ;; MEM1[6480h]
         (li 8 #x00) (lwbrx 7 18 8) (cmpwi 7 #x5345) (bne fail)
         (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 #x0262) (bne fail)
         (li 8 #x08) (lwbrx 7 18 8) (cmpwi 7 #x0020) (bne fail)
         (li 8 #x0C) (lwbrx 7 18 8) (cmpwi 7 #x1234) (bne fail)
         ;; MEM2[90008000h]
         (li 8 #x00) (lwbrx 7 19 8) (cmpwi 7 #x5345) (bne fail)
         (li 8 #x04) (lwbrx 7 19 8) (cmpwi 7 #x0262) (bne fail)
         (li 8 #x08) (lwbrx 7 19 8) (cmpwi 7 #x0020) (bne fail)
         (li 8 #x0C) (lwbrx 7 19 8) (cmpwi 7 #x1234) (bne fail)

         ;; Stamp pass verify = 600D0262h (BE) into MEM1[4010h]
         (lis 9 #x600D) (ori 9 9 #x0262)
         (stw 9 #x10 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0262)
         (stw 9 #x10 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 7. Run live dual-CPU execution: Starlet init -> 3-round /dev/stm/immediate IPC -> DEC IRQ + MEM2 verify.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 32768 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem-read32-le #x00005000)
        (mem-read32-le #x00005004)
        (mem-read32-le #x00005008)
        (mem-read32-le #x0000500C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D~%"
        (mem-read32-le #x00006000)
        (mem-read32-le #x0000600C)
        (mem-read32-le #x00006008)
        (mem-read32-le #x00006004))
(format t "round2-stm: cmd ~D fd ~D ioctl ~4,'0X result ~D~%"
        (mem-read32-le #x00006040)
        (mem-read32-le #x00006048)
        (mem-read32-le #x0000604C)
        (mem-read32-le #x00006044))
(format t "round2-mem1: seep ~4,'0X ~4,'0X gpiob ~8,'0X timer ~8,'0X~%"
        (mem-read32-le #x00006480)
        (mem-read32-le #x00006484)
        (mem-read32-le #x00006488)
        (mem-read32-le #x0000648C))
(format t "round2-mem2: seep ~4,'0X ~4,'0X gpiob ~8,'0X timer ~8,'0X~%"
        (mem-read32-le #x10008000)
        (mem-read32-le #x10008004)
        (mem-read32-le #x10008008)
        (mem-read32-le #x1000800C))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem-read32-le #x00006080)
        (mem-read32-le #x00006088)
        (mem-read32-le #x00006084)
        (mem-read32-le #x00004000)
        (mem-read32-le #x0000501C))
(format t "dec-irq: cnt ~D srr1 ~8,'0X~%"
        (sys.gc::gc-read32 #x00004030)
        (sys.gc::gc-read32 #x00004038))
(format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem-read32-le #x00004008)
        (mem-read32-le #x00005010)
        (mem-read32-le #x00005014)
        (mem-read32-le #x00005018)
        (mem-read32-le #x00005020)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
