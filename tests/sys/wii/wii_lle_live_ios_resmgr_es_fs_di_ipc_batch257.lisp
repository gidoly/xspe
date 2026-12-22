;;;; wii_lle_live_ios_resmgr_es_fs_di_ipc_batch257.lisp - Wii LLE Batch 257:
;;;; Live Dual-CPU Starlet Mini-IOS Resource Manager + Broadway Multi-Command IPC.
;;;;
;;;;   3-round IOS-style IPC resource manager running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN  (cmd=1, tag="/dev/es" 45530001h) @ 00006000h
;;;;                -> Starlet assigns fd=3, writes result=3, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=0Bh ES_GetDeviceID) @ 00006040h
;;;;                -> Starlet reads OTP slot 20 (HW_OTPCMD/HW_OTPDATA), runs HW SHA-1
;;;;                   (0D030000h) over the 64-byte request buffer, writes H0..H4 + OTP
;;;;                   word to out_buf (000060C0h), sets result=0, replies 00006040h.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h
;;;;                -> Starlet closes fd=3, clears fd_open=0, sets result=0, replies 00006080h.
;;;;   Broadway verifies all 3 round replies, fd==3, exact OTP + HW SHA-1 digest word 0,
;;;;   and stamps verify = 600D0257h into MEM1[4010h].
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
;;;     +10h: verify       (Broadway main writes BE 600D0257h pass / DEAD0257h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070257h)     +18h: close_count
;;;     +04h: rst_post     (FFFFFFFFh)     +1Ch: fd_open
;;;     +08h: ahbprot_pre  (00000000h)     +20h: last_cmd
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +24h: otp_val
;;;     +10h: open_count                   +28h: sha1_w0
;;;     +14h: ioctl_count
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_IOCTL struct (LE, 64 bytes — also HW SHA-1 input block)
;;;   00006080h: Round 3 IOS_CLOSE struct (LE)
;;;   000060C0h: Round 2 ES_GetDeviceID out_buf (LE: H0..H4 + OTP word)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), and IPC request/output structs (6000h).
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Seed OTP slot 20 (device ID) for ES_GetDeviceID.
(starlet-set-otp-word 20 #x12345257)

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS Resource Manager IRQ handler @ SRAM 080h..218h.
;;    Handles cmd=1 (IOS_OPEN "/dev/es"), cmd=6 (IOS_IOCTL ES_GetDeviceID + OTP + HW SHA-1),
;;    and cmd=2 (IOS_CLOSE).
(let ((irq-words
       '(
         #xE59FA16C #xE59F916C #xE59F716C #xE59A8000
         #xE5981000 #xE5871020 #xE3510001 #x0A000004
         #xE3510006 #x0A00000F #xE3510002 #x0A00003B
         #xEA000047 #xE598200C #xE59F3140 #xE1520003
         #x1A000043 #xE3A02003 #xE5882008 #xE5882004
         #xE3A02001 #xE587201C #xE5972010 #xE2822001
         #xE5872010 #xEA00003C #xE597201C #xE3520001
         #x1A000037 #xE5982008 #xE3520003 #x1A000034
         #xE598200C #xE352000B #x1A000031 #xE59F20F0
         #xE58A21EC #xE59A41F0 #xE5874024 #xE59F20E4
         #xE5892008 #xE59F20E0 #xE589200C #xE59F20DC
         #xE5892010 #xE59F20D8 #xE5892014 #xE59F20D4
         #xE5892018 #xE5982010 #xE5892004 #xE3A02102
         #xE5892000 #xE5985018 #xE5992008 #xE5852000
         #xE5872028 #xE599200C #xE5852004 #xE5992010
         #xE5852008 #xE5992014 #xE585200C #xE5992018
         #xE5852010 #xE5854014 #xE3A02000 #xE5882004
         #xE5972014 #xE2822001 #xE5872014 #xEA00000E
         #xE597201C #xE3520001 #x1A000009 #xE5982008
         #xE3520003 #x1A000006 #xE3A02000 #xE587201C
         #xE5882004 #xE5972018 #xE2822001 #xE5872018
         #xEA000001 #xE3E02000 #xE5882004 #xE58A8008
         #xE3A04015 #xE58A400C #xE3A04101 #xE58A4038
         #xE25EF004 #x0D800000 #x0D030000 #x00005000
         #x45530001 #x80000014 #x67452301 #xEFCDAB89
         #x98BADCFE #x10325476 #xC3D2E1F0))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h..35Ch:
;;    Write ios_boot marker, enable IPC IRQ, unmask CPSR (0x53), release Broadway via
;;    HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194
         #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90
         #xEAFFFFFD #x0D800000 #x00005000 #xB0070257))
      (off #x300))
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

    ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/es" 45530001h) @ 00006000h ===
    (lis 15 #x8000) (ori 15 15 #x6000)
    (li 6 1) (li 8 #x00) (stwbrx 6 15 8) ; cmd = 1
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8) ; result = 0
    (li 6 0) (li 8 #x08) (stwbrx 6 15 8) ; fd = 0
    (lis 6 #x4553) (ori 6 6 #x0001)
    (li 8 #x0C) (stwbrx 6 15 8)          ; arg0 = "/dev/es" tag
    (lis 5 #x8000) (ori 5 5 #x4000)
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)  ; ipc_done = 0
    (lis 6 #x0000) (ori 6 6 #x6000)
    (stw 6 0 3)                          ; HW_IPC_PPCMSG = 00006000h
    (li 6 #x11) (stw 6 4 3)              ; HW_IPC_PPCCTRL = IY1|X1
    wait_r1
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r1)
    ;; Reload base regs after #x500 clobbered r8..r12
    (lis 3 #xCD00)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 15 #x8000) (ori 15 15 #x6000)
    ;; Verify Round 1: reply==6000h, fd==3, result==3
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)
    (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 3) (bne fail)

    ;; === Round 2: IOS_IOCTL (cmd=6, fd=3, ioctl=0Bh ES_GetDeviceID) @ 00006040h ===
    (lis 16 #x8000) (ori 16 16 #x6040)
    (li 6 6) (li 8 #x00) (stwbrx 6 16 8)       ; cmd = 6
    (li 6 0) (li 8 #x04) (stwbrx 6 16 8)       ; result = 0
    (li 6 3) (li 8 #x08) (stwbrx 6 16 8)       ; fd = 3
    (li 6 #x0B) (li 8 #x0C) (stwbrx 6 16 8)    ; ioctl = 0Bh
    (lis 6 #x0000) (ori 6 6 #x6040)
    (li 8 #x10) (stwbrx 6 16 8)                ; in_buf = 00006040h
    (li 6 64) (li 8 #x14) (stwbrx 6 16 8)      ; in_len = 64
    (lis 6 #x0000) (ori 6 6 #x60C0)
    (li 8 #x18) (stwbrx 6 16 8)                ; out_buf = 000060C0h
    (li 6 24) (li 8 #x1C) (stwbrx 6 16 8)      ; out_len = 24
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
    (lis 6 #x0000) (ori 6 6 #x6040)
    (stw 6 0 3)                                ; HW_IPC_PPCMSG = 00006040h
    (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
    wait_r2
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r2)
    ;; Reload base regs
    (lis 3 #xCD00)
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 16 #x8000) (ori 16 16 #x6040)
    (lis 17 #x8000) (ori 17 17 #x60C0)
    ;; Verify Round 2: reply==6040h, result==0, sha1_w0==6E1A34B4h, otp==12345257h
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 0) (bne fail)
    (li 8 #x00) (lwbrx 7 17 8)
    (lis 9 #x6E1A) (ori 9 9 #x34B4) (cmpw 7 9) (bne fail)
    (li 8 #x14) (lwbrx 7 17 8)
    (lis 9 #x1234) (ori 9 9 #x5257) (cmpw 7 9) (bne fail)

    ;; === Round 3: IOS_CLOSE (cmd=2, fd=3) @ 00006080h ===
    (lis 18 #x8000) (ori 18 18 #x6080)
    (li 6 2) (li 8 #x00) (stwbrx 6 18 8)       ; cmd = 2
    (li 6 0) (li 8 #x04) (stwbrx 6 18 8)       ; result = 0
    (li 6 3) (li 8 #x08) (stwbrx 6 18 8)       ; fd = 3
    (li 6 0) (li 8 #x04) (stwbrx 6 5 8)        ; ipc_done = 0
    (lis 6 #x0000) (ori 6 6 #x6080)
    (stw 6 0 3)                                ; HW_IPC_PPCMSG = 00006080h
    (li 6 #x11) (stw 6 4 3)                    ; HW_IPC_PPCCTRL = IY1|X1
    wait_r3
    (li 8 #x04) (lwbrx 7 5 8)
    (cmpwi 7 0) (beq wait_r3)
    ;; Reload base regs
    (lis 5 #x8000) (ori 5 5 #x4000)
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 18 #x8000) (ori 18 18 #x6080)
    ;; Verify Round 3: reply==6080h, result==0, round_count==3, fd_open==0
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 18 8) (cmpwi 7 0) (bne fail)
    (li 8 #x08) (lwbrx 7 5 8) (cmpwi 7 3) (bne fail)
    (li 8 #x1C) (lwbrx 7 14 8) (cmpwi 7 0) (bne fail)

    ;; Stamp pass verify = 600D0257h (BE)
    (lis 9 #x600D) (ori 9 9 #x0257)
    (stw 9 #x10 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0257)
    (stw 9 #x10 5)
    spin
    (b spin))
  #x80010000))

;; 6. Run live dual-CPU execution: Starlet init -> Broadway 3-round IOS IPC.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 16384 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "round1-open: cmd ~D tag ~8,'0X fd ~D result ~D reply ~8,'0X~%"
        (mem1-read32-le #x00006000)
        (mem1-read32-le #x0000600C)
        (mem1-read32-le #x00006008)
        (mem1-read32-le #x00006004)
        #x00006000)
(format t "round2-ioctl: cmd ~D fd ~D ioctl ~2,'0X result ~D reply ~8,'0X otp ~8,'0X~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00006044)
        #x00006040
        (mem1-read32-le #x000060D4))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (mem1-read32-le #x000060C0)
        (mem1-read32-le #x000060C4)
        (mem1-read32-le #x000060C8)
        (mem1-read32-le #x000060CC)
        (mem1-read32-le #x000060D0))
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
