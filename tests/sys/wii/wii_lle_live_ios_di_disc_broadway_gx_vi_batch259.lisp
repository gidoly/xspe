;;;; wii_lle_live_ios_di_disc_broadway_gx_vi_batch259.lisp - Wii LLE Batch 259:
;;;; Live Dual-CPU Starlet Mini-IOS /dev/di Disc Drive Read (IOS_OPEN + IOS_IOCTL
;;;; DI_Read via real Hollywood DI registers 0D006000h + HW SHA-1 0D030000h +
;;;; IOS_CLOSE) + Broadway GX Triangle EFB->XFB + VI Display.
;;;;
;;;;   3-round IOS-style IPC workflow running on Starlet ARM926EJ-S serving
;;;;   Broadway PPC32 requests using real IOS IPC command structs in MEM1:
;;;;     - Round 1: IOS_OPEN (cmd=1, tag="/dev/di" 44490001h) @ 00006000h
;;;;                -> Starlet assigns fd=5, writes result=5, replies 00006000h via Y1.
;;;;     - Round 2: IOS_IOCTL (cmd=6, fd=5, ioctl=70h DI_Read, in_ptr=00006140h,
;;;;                in_len=8, out_ptr=00006200h, out_len=64) @ 00006040h
;;;;                -> Starlet programs real Hollywood DI registers (0D006000h) to DMA
;;;;                   64 bytes of seeded Wii disc header ("RVL0" + magic 5D1C9EA3h)
;;;;                   into MEM1[6200h], verifies DI completion & W1C acks, computes
;;;;                   HW SHA-1 (0D030000h) over the 64B payload, stores H0 to
;;;;                   MEM1[4020h] and H0..H4 to MEM1[5040h..5050h], W1C clears
;;;;                   HW_ARMIRQFLAG/HW_PPCIRQFLAG for DI/SHA, sets result=64, and
;;;;                   replies 00006040h via Y1.
;;;;     - Round 3: IOS_CLOSE (cmd=2, fd=5) @ 00006080h
;;;;                -> Starlet closes fd=5, clears fd_open=0, sets result=0, replies 00006080h.
;;;;   Broadway verifies all 3 /dev/di IPC rounds, the disc header magics and
;;;;   SHA-1 H0, configures VI (TFBL=00100000h, DCR=0005h), draws a live GX colored
;;;;   triangle through WGP (CC008000h), copies EFB->XFB (MEM1 00100000h), emits
;;;;   PE_TOKEN (0259h) and PE_FINISH, verifies non-zero XFB pixels, and stamps
;;;;   verify = 600D0259h into MEM1[4010h].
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
;;;   00004000h: IPC mailbox (LE except verify BE)
;;;     +00h: reply_ptr    (last HW_IPC_ARMMSG saved by Broadway #x500 IRQ handler)
;;;     +04h: ipc_done     (Broadway #x500 IRQ handler sets 1)
;;;     +08h: round_count  (Broadway #x500 IRQ handler increments)
;;;     +10h: verify       (Broadway main writes BE 600D0259h pass / DEAD0259h fail)
;;;     +20h: sha1_h0      (Starlet writes HW SHA-1 H0 of 64B disc header)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070259h)     +20h: last_cmd
;;;     +04h: rst_post     (FFFFFFFFh)     +24h: di_sr
;;;     +08h: ahbprot_pre  (00000000h)     +28h: di_irq
;;;     +0Ch: ahbprot_post (FFFFFFFFh)     +2Ch: sha_irq
;;;     +10h: open_count                   +30h: in_off
;;;     +14h: ioctl_count                  +34h: in_len
;;;     +18h: close_count                  +38h: out_ptr
;;;     +1Ch: fd_open                      +40h..+50h: sha1_h0..h4
;;;   00005100h: Broadway GX / PE / VI readback buffer (BE)
;;;     +00h: VI_TFBL      (00100000h)     +14h: EFB pixel (5,5) (FF2080E0h)
;;;     +04h: VI_DCR       (00000005h)     +18h: XFB YUYV @100000 (6FB86F4Fh)
;;;     +08h: PE_SR (set)  (0000000Fh)     +1Ch: CP_SR (0000000Ch)
;;;     +0Ch: PE_TOKEN     (00000259h)     +20h: PI_INTSR & 0600h (00000600h)
;;;     +10h: PE_SR (clr)  (00000003h)
;;;   00006000h: Round 1 IOS_OPEN struct (LE)
;;;   00006040h: Round 2 IOS_IOCTL struct (LE)
;;;   00006080h: Round 3 IOS_CLOSE struct (LE)
;;;   00006140h: DI_Read input descriptor (disc_off=0, len=64)
;;;   00006200h: DI DMA output buffer (64B Wii disc header, BE bytes from image)
;;;   00100000h: XFB framebuffer target in MEM1

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Mount synthetic 512-byte Wii disc image seeded with "RVL0" + magic 5D1C9EA3h.
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0))
      (hdr '(#x52564C30 #x30310000 #x00000000 #x00000259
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
  (ref-host-file-put "batch259_di.gcm" img)
  (setq *ref-host-args* '("batch259_di.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (sys.gc::di-mount-handle h #x200))

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX readback (5100h),
;; IPC/DI buffers (6000h..62FFh), and XFB target (100000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 192)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Scrub HW SHA state so Starlet must hash the live DI DMA payload.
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

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA0000BE) ; Reset -> main (300h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/di IRQ handler @ SRAM 080h..288h.
;;    Handles cmd=1 (IOS_OPEN "/dev/di" 44490001h -> fd=5),
;;            cmd=6 (IOS_IOCTL 70h DI_Read -> HW DI 0D006000h DMA -> HW SHA-1 0D030000h),
;;            cmd=2 (IOS_CLOSE fd=5).
(let ((irq-words
       '(
         #xE59FA1D4 #xE59F71D4 #xE59A8000 #xE5981000
         #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000F #xE3510002 #x0A000056 #xEA000062
         #xE598200C #xE59F31A8 #xE1520003 #x1A00005E
         #xE3A02005 #xE5882008 #xE5882004 #xE3A02001
         #xE587201C #xE5972010 #xE2822001 #xE5872010
         #xEA000057 #xE597201C #xE3520001 #x1A000052
         #xE5982008 #xE3520005 #x1A00004F #xE598200C
         #xE3520070 #x1A00004C #xE5985010 #xE5954000
         #xE5874030 #xE5986018 #xE5876038 #xE598301C
         #xE5873034 #xE59FB13C #xE3A0200A #xE58B2000
         #xE59F2134 #xE58B2008 #xE1A02124 #xE58B200C
         #xE58B3010 #xE58B6014 #xE58B3018 #xE3A02003
         #xE58B201C #xE59B2000 #xE5872024 #xE59A2038
         #xE5872028 #xE3A0201A #xE58B2000 #xE3A02004
         #xE58A2038 #xE58A2030 #xE59FC0F0 #xE59F20F0
         #xE58C2008 #xE59F20EC #xE58C200C #xE59F20E8
         #xE58C2010 #xE59F20E4 #xE58C2014 #xE59F20E0
         #xE58C2018 #xE58C6004 #xE3A024C0 #xE58C2000
         #xE59A2038 #xE587202C #xE59F40C8 #xE59C2008
         #xE5842000 #xE5872040 #xE59C200C #xE5872044
         #xE59C2010 #xE5872048 #xE59C2014 #xE587204C
         #xE59C2018 #xE5872050 #xE3A02008 #xE58A2038
         #xE58A2030 #xE5883004 #xE5972014 #xE2822001
         #xE5872014 #xEA00000E #xE597201C #xE3520001
         #x1A000009 #xE5982008 #xE3520005 #x1A000006
         #xE3A02000 #xE587201C #xE5882004 #xE5972018
         #xE2822001 #xE5872018 #xEA000001 #xE3E02000
         #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000
         #x00005000 #x44490001 #x0D006000 #xA8000000
         #x0D030000 #x67452301 #xEFCDAB89 #x98BADCFE
         #x10325476 #xC3D2E1F0 #x00004020))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 300h..35Ch:
;;    Write ios_boot marker (B0070259h), enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then enter WFI loop.
(let ((main-words
       '(
         #xE59FA04C #xE59F704C #xE59F104C #xE5871000
         #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194
         #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90
         #xEAFFFFFD #x0D800000 #x00005000 #xB0070259))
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

          ;; === Round 1: IOS_OPEN (cmd=1, tag="/dev/di" 44490001h) @ 00006000h ===
          (lis 15 #x8000) (ori 15 15 #x6000)
          (li 6 1) (li 8 #x00) (stwbrx 6 15 8) ; cmd = 1
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8) ; result = 0
          (li 6 0) (li 8 #x08) (stwbrx 6 15 8) ; fd = 0
          (lis 6 #x4449) (ori 6 6 #x0001)
          (li 8 #x0C) (stwbrx 6 15 8)          ; arg0 = "/dev/di" tag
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
          ;; Verify Round 1: reply==6000h, fd==5, result==5
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 5) (bne fail)
          (li 8 #x08) (lwbrx 7 15 8) (cmpwi 7 5) (bne fail)

          ;; === Round 2: IOS_IOCTL (cmd=6, fd=5, ioctl=70h DI_Read) @ 00006040h ===
          (lis 16 #x8000) (ori 16 16 #x6040)
          (lis 18 #x8000) (ori 18 18 #x6140)
          ;; Build input descriptor (disc_off=0, len=64) @ 00006140h
          (li 6 0) (li 8 #x00) (stwbrx 6 18 8)       ; disc_off = 0
          (li 6 64) (li 8 #x04) (stwbrx 6 18 8)      ; len = 64
          ;; Build IOS_IOCTL command struct @ 00006040h
          (li 6 6) (li 8 #x00) (stwbrx 6 16 8)       ; cmd = 6
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)       ; result = 0
          (li 6 5) (li 8 #x08) (stwbrx 6 16 8)       ; fd = 5
          (li 6 #x70) (li 8 #x0C) (stwbrx 6 16 8)    ; ioctl = 70h (DI_Read)
          (lis 6 #x0000) (ori 6 6 #x6140)
          (li 8 #x10) (stwbrx 6 16 8)                ; in_ptr = 00006140h
          (li 6 8) (li 8 #x14) (stwbrx 6 16 8)       ; in_len = 8
          (lis 6 #x0000) (ori 6 6 #x6200)
          (li 8 #x18) (stwbrx 6 16 8)                ; out_ptr = 00006200h
          (li 6 64) (li 8 #x1C) (stwbrx 6 16 8)      ; out_len = 64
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
          (lis 17 #x8000) (ori 17 17 #x6200)
          ;; Verify Round 2: reply==6040h, result==64, "RVL0" + magic 5D1C9EA3h, SHA-1 H0
          (li 8 #x00) (lwbrx 7 5 8)
          (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 64) (bne fail)
          (lwz 7 #x00 17)
          (lis 9 #x5256) (ori 9 9 #x4C30) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 17) (cmpwi 7 #x0259) (bne fail)
          (lwz 7 #x18 17)
          (lis 9 #x5D1C) (ori 9 9 #x9EA3) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 17)
          (lis 9 #x5749) (ori 9 9 #x490F) (cmpw 7 9) (bne fail)
          (li 8 #x20) (lwbrx 7 5 8)
          (lis 9 #x20FC) (ori 9 9 #x2C34) (cmpw 7 9) (bne fail)

          ;; === Round 3: IOS_CLOSE (cmd=2, fd=5) @ 00006080h ===
          (lis 18 #x8000) (ori 18 18 #x6080)
          (li 6 2) (li 8 #x00) (stwbrx 6 18 8)       ; cmd = 2
          (li 6 0) (li 8 #x04) (stwbrx 6 18 8)       ; result = 0
          (li 6 5) (li 8 #x08) (stwbrx 6 18 8)       ; fd = 5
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

          ;; === Live Broadway GX Triangle + EFB->XFB + VI Display ===
          ;; r11 = GX/PE/VI readback buffer EA (80005100h)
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
        ;; Emit PE_TOKEN (BP 48h = 0259h) and PE_FINISH (BP 45h = 0002h)
        (gx-bp-insns #x48 #x000259)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 11)  ; [5108h] = PE_SR (expect 000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 11)  ; [510Ch] = PE_TOKEN (expect 0259h)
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
          (lwz 7 #x0C 11) (cmpwi 7 #x0259) (bne fail)
          (lwz 7 #x10 11) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x20 11) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 11) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x14 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x18 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (cmpwi 23 0) (beq fail)
          ;; Stamp pass verify = 600D0259h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0259)
          (stw 9 #x10 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0259)
          (stw 9 #x10 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution: Starlet init -> 3-round /dev/di IPC -> Broadway GX/VI.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 32768 4)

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
(format t "round2-ioctl: cmd ~D fd ~D ioctl ~2,'0X off ~D len ~D dst ~8,'0X result ~D disr ~8,'0X irq ~8,'0X/~8,'0X~%"
        (mem1-read32-le #x00006040)
        (mem1-read32-le #x00006048)
        (mem1-read32-le #x0000604C)
        (mem1-read32-le #x00005030)
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00005038)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C))
(format t "round2-disc: ~8,'0X ~8,'0X ~8,'0X ~8,'0X magic ~8,'0X tail ~8,'0X~%"
        (sys.gc::gc-read32 #x00006200)
        (sys.gc::gc-read32 #x00006204)
        (sys.gc::gc-read32 #x00006208)
        (sys.gc::gc-read32 #x0000620C)
        (sys.gc::gc-read32 #x00006218)
        (sys.gc::gc-read32 #x0000623C))
(format t "round2-sha1: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X mbox ~8,'0X~%"
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005050)
        (mem1-read32-le #x00004020))
(format t "round3-close: cmd ~D fd ~D result ~D reply ~8,'0X fd-open ~D~%"
        (mem1-read32-le #x00006080)
        (mem1-read32-le #x00006088)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000501C))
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
