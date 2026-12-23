;;;; wii_lle_live_gx_index16_trifan_cull_xfmtx_ipc_batch287.lisp - Wii LLE Batch 287:
;;;; Live Dual-CPU Broadway GX INDEX16 Vertex Arrays (VCD_LO=00006600h, mode 3) +
;;;; TRIANGLE_FAN (#xA0) + Backface Culling (GENMODE BP #x00 bits 15:14 = 1, back cull) +
;;;; XF Position Matrix 0 Translation (XF #x0003/#x0007 = +8.0f) + EFB->XFB0 Copy +
;;;; PE_TOKEN (#x0287) / PE_FINISH + Starlet Mini-IOS /dev/stm/immediate IPC.
;;;;
;;;;   - INDEX16 vertex arrays built by Broadway in MEM1 RAM:
;;;;       * Position array (s16 XYZ, stride 6 bytes, CP #xA0=00120000h, #xB0=6):
;;;;           0..3:  ( 0,  0, 80) (16,  0, 80) (16, 16, 80) ( 0, 16, 80)  ; Pass 1 CW fan (bg)
;;;;           4..6:  ( 0,  0, 40) ( 0,  8, 40) ( 8,  0, 40)               ; Pass 2a CCW red (culled)
;;;;           7..9:  ( 8,  0, 40) (16,  0, 40) (12,  8, 40)               ; Pass 2b CW green (accepted)
;;;;           10..13:( 0,  0, 40) ( 8,  0, 40) ( 8,  8, 40) ( 0,  8, 40)  ; Pass 3 local CW fan
;;;;       * Color0 array (RGBA8, stride 4 bytes, CP #xA2=00120100h, #xB2=4):
;;;;           0: 2080E0FFh (bg blue     -> EFB ARGB FF2080E0h)
;;;;           1: E02020FFh (culled red  -> EFB ARGB FFE02020h, must NOT appear)
;;;;           2: 20E040FFh (green       -> EFB ARGB FF20E040h)
;;;;           3: E0A020FFh (orange/gold -> EFB ARGB FFE0A020h)
;;;;       * CP #x50 (VCD_LO) = 00006600h (pos=INDEX16(3), col0=INDEX16(3))
;;;;       * CP #x60 (VCD_HI) = 00000000h
;;;;       * CP #x70 (VAT0_A) = 00014007h (pos s16 XYZ shift=0, col0 RGBA8)
;;;;   - 3 GX passes streamed directly through the write-gather pipe (CC008000h):
;;;;       * Pass 1 (cull=0, identity XF mtx 0): TRIANGLE_FAN (#xA0) 4 INDEX16 verts -> [0..16]x[0..16] bg
;;;;       * Pass 2 (GENMODE #x00 = 004010h, cull=1 back, area<0 culled per src/isa/gx/raster.lisp):
;;;;           - TRIANGLES (#x90) CCW red over (4,4)    -> CULLED (EFB (4,4) stays FF2080E0h)
;;;;           - TRIANGLES (#x90) CW green over (12,4)  -> ACCEPTED (EFB (12,4) becomes FF20E040h)
;;;;       * Pass 3 (XF #x0003=41000000h tx=+8.0f, XF #x0007=41000000h ty=+8.0f):
;;;;           - TRIANGLE_FAN (#xA0) local [0..8]x[0..8] translated to [8..16]x[8..16]
;;;;             -> EFB (12,12) becomes FFE0A020h; (4,4) and (4,12) stay FF2080E0h
;;;;   - Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) with BP #x52 = 004003h (no copy clear):
;;;;       * XFB0[0] = 6FB86F4Fh (YUYV of bg color 2080E0FFh).
;;;;   - Emit PE_TOKEN=0287h & PE_FINISH, set VI_TFBL=00100000h, send (tl_px, br_px)
;;;;     digest to Starlet over IPC (/dev/stm/immediate, fd=8, 4 rounds:
;;;;     OPEN / IOCTL tl / IOCTL br / CLOSE).
;;;;   - Starlet verifies & replies with ACK (5A5A0287h) + combined XOR (00C020C0h),
;;;;     and Broadway stamps verify=600D0287h into MEM1[4010h].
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

(defun gx-draw-hdr-insns (op count)
  `((li 4 ,(logand op #xFF)) (stb 4 0 18)
    (li 4 ,(logand count #xFFFF)) (sth 4 0 18)))

(defun gx-idx16-pc-insns (pos-idx col-idx)
  `((lis 4 ,(logand pos-idx #xFFFF))
    (ori 4 4 ,(logand col-idx #xFFFF))
    (stw 4 0 18)))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0287h pass / DEAD0287h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070287h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: tl_px        (FF2080E0h)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: br_px        (FFE0A020h)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (00C020C0h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0287h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl      (00100000h)   +1Ch: tl_px        (FF2080E0h)
;;;     +04h: vi_dcr       (0005h)       +20h: tr_px        (FF20E040h)
;;;     +08h: pe_sr        (000Fh)       +24h: bl_px        (FF2080E0h)
;;;     +0Ch: pe_tok       (0287h)       +28h: br_px        (FFE0A020h)
;;;     +10h: pe_sr_post   (0003h)       +2Ch: xfb0         (6FB86F4Fh)
;;;     +14h: pi_pe        (0600h)       +30h: ack_combined (00C020C0h)
;;;     +18h: cp_sr        (000Ch)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: tl_px, br_px)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0287h, tl_px ^ br_px)
;;;   00100000h: XFB0 (display copy target)
;;;   00120000h: Indexed position array (14 x s16 XYZ, stride 6 bytes = 84 bytes)
;;;   00120100h: Indexed color0 array   ( 4 x RGBA8,   stride 4 bytes = 16 bytes)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX telemetry (5100h),
;; IPC/digest buffers (6000h..64FFh), XFB0 target (100000h), and vertex buffers (120000h..1202FFh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))
(dotimes (i 192)
  (sys.gc::gc-write32 (+ #x00120000 (ash i 2)) 0))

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
(starlet-sram-write32 #x000 #xEA0000DE) ; Reset -> main (380h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC   -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ   -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet mini-IOS /dev/stm/immediate IRQ handler @ SRAM 080h..1BFh (80 words).
(let ((irq-words
       '(#xE59FA124 #xE59F7124 #xE59A8000 #xE5981000 #xE5871020 #xE3510001 #x0A000004 #xE3510006
         #x0A00000D #xE3510002 #x0A00002C #xEA000036 #xE598200C #xE59F30F8 #xE1520003 #x1A000032
         #xE3A02008 #xE5882004 #xE587201C #xE5972010 #xE2822001 #xE5872010 #xEA00002D #xE5982008
         #xE3520008 #x1A000028 #xE598200C #xE59F30C4 #xE1520003 #x1A000024 #xE5984010 #xE5985018
         #xE5946000 #xE5972014 #xE3520000 #x1A000006 #xE5876024 #xE59F90A0 #xE5879030 #xE5859000
         #xE3A09000 #xE5859004 #xEA000006 #xE5876028 #xE5979024 #xE0299006 #xE587902C #xE59FB078
         #xE585B000 #xE5859004 #xE3A02000 #xE5882004 #xE5972014 #xE2822001 #xE5872014 #xEA00000C
         #xE5982008 #xE597301C #xE1520003 #x1A000006 #xE3A02000 #xE587201C #xE5882004 #xE5972018
         #xE2822001 #xE5872018 #xEA000001 #xE3E02000 #xE5882004 #xE58A8008 #xE3A04015 #xE58A400C
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0287))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070287h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070287))
      (off #x380))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Broadway real-mode External IRQ (#x500) handler (MSR[DR]=0, PA 00004000h).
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
;;    Long-lived regs (survive #x500 clobbering r8..r12):
;;      r14=gx_telem(80005100h), r15=mb(80004000h), r16=ipc_base(80006000h),
;;      r17=in_buf(80006400h), r18=wgp(CC008000h), r19=ack_buf(80006480h),
;;      r21=tl_px(FF2080E0h), r23=br_px(FFE0A020h).
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; Base pointers
          (lis 14 #x8000) (ori 14 14 #x5100)
          (lis 15 #x8000) (ori 15 15 #x4000)
          (lis 16 #x8000) (ori 16 16 #x6000)
          (lis 17 #x8000) (ori 17 17 #x6400)
          (lis 18 #xCC00) (ori 18 18 #x8000)
          (lis 19 #x8000) (ori 19 19 #x6480)
          ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          (li 4 #x4000) (stw 4 4 3)
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)

          ;; === Round 1: IOS_OPEN "/dev/stm/immediate" (53544D30h) @ 6000h ===
          (li 6 1) (li 8 #x00) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x08) (stwbrx 6 16 8)
          (lis 6 #x5354) (ori 6 6 #x4D30) (li 8 #x0C) (stwbrx 6 16 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r1
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r1)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 16 8) (cmpwi 7 8) (bne fail)

          ;; === Build INDEX16 position array (s16 XYZ, stride 6) @ MEM1 PA 00120000h ===
          ;;     0..3:  ( 0,  0, 80) (16,  0, 80) (16, 16, 80) ( 0, 16, 80)
          ;;     4..6:  ( 0,  0, 40) ( 0,  8, 40) ( 8,  0, 40)
          ;;     7..9:  ( 8,  0, 40) (16,  0, 40) (12,  8, 40)
          ;;     10..13:( 0,  0, 40) ( 8,  0, 40) ( 8,  8, 40) ( 0,  8, 40)
          (lis 22 #x8012)
          (li 4 0)  (sth 4 #x00 22) (li 4 0)  (sth 4 #x02 22) (li 4 80) (sth 4 #x04 22)
          (li 4 16) (sth 4 #x06 22) (li 4 0)  (sth 4 #x08 22) (li 4 80) (sth 4 #x0A 22)
          (li 4 16) (sth 4 #x0C 22) (li 4 16) (sth 4 #x0E 22) (li 4 80) (sth 4 #x10 22)
          (li 4 0)  (sth 4 #x12 22) (li 4 16) (sth 4 #x14 22) (li 4 80) (sth 4 #x16 22)
          (li 4 0)  (sth 4 #x18 22) (li 4 0)  (sth 4 #x1A 22) (li 4 40) (sth 4 #x1C 22)
          (li 4 0)  (sth 4 #x1E 22) (li 4 8)  (sth 4 #x20 22) (li 4 40) (sth 4 #x22 22)
          (li 4 8)  (sth 4 #x24 22) (li 4 0)  (sth 4 #x26 22) (li 4 40) (sth 4 #x28 22)
          (li 4 8)  (sth 4 #x2A 22) (li 4 0)  (sth 4 #x2C 22) (li 4 40) (sth 4 #x2E 22)
          (li 4 16) (sth 4 #x30 22) (li 4 0)  (sth 4 #x32 22) (li 4 40) (sth 4 #x34 22)
          (li 4 12) (sth 4 #x36 22) (li 4 8)  (sth 4 #x38 22) (li 4 40) (sth 4 #x3A 22)
          (li 4 0)  (sth 4 #x3C 22) (li 4 0)  (sth 4 #x3E 22) (li 4 40) (sth 4 #x40 22)
          (li 4 8)  (sth 4 #x42 22) (li 4 0)  (sth 4 #x44 22) (li 4 40) (sth 4 #x46 22)
          (li 4 8)  (sth 4 #x48 22) (li 4 8)  (sth 4 #x4A 22) (li 4 40) (sth 4 #x4C 22)
          (li 4 0)  (sth 4 #x4E 22) (li 4 8)  (sth 4 #x50 22) (li 4 40) (sth 4 #x52 22)

          ;; === Build INDEX16 color0 array (RGBA8, stride 4) @ MEM1 PA 00120100h ===
          ;;     0: 2080E0FFh (bg blue)     1: E02020FFh (culled red)
          ;;     2: 20E040FFh (green)       3: E0A020FFh (orange/gold)
          (lis 22 #x8012) (ori 22 22 #x0100)
          (lis 4 #x2080) (ori 4 4 #xE0FF) (stw 4 #x00 22)
          (lis 4 #xE020) (ori 4 4 #x20FF) (stw 4 #x04 22)
          (lis 4 #x20E0) (ori 4 4 #x40FF) (stw 4 #x08 22)
          (lis 4 #xE0A0) (ori 4 4 #x20FF) (stw 4 #x0C 22)

          ;; === Configure VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = vi_dcr
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22))     ; PE_SR enable token & finish IRQs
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
        ;; Color channel 0: unlit vertex color; 0 texgens
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 0)
        ;; BP scissor offset (0,0), scissor [0..15]x[0..15], GENMODE (cull=0 off, 1 TEV stage)
        ;; ZMODE = LEQUAL + ZUPDATE (000017h), CMODE0 = 000018h (blend off, color+alpha update)
        ;; ALPHAFUNC = 3F0000h (ALWAYS AND ALWAYS)
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000010)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        ;; TREF0 disabled; TEV0 outputs RASC / RASA directly
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP indexed vertex array base/stride (attr 0 = pos, attr 2 = col0)
        (gx-cp-insns #xA0 #x00120000)
        (gx-cp-insns #xB0 #x00000006)
        (gx-cp-insns #xA2 #x00120100)
        (gx-cp-insns #xB2 #x00000004)
        ;; CP VCD_LO/HI (pos=INDEX16(3), col0=INDEX16(3)), VAT0 A/B/C (pos s16 XYZ, col0 RGBA8)
        (gx-cp-insns #x50 #x00006600)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; === Pass 1: TRIANGLE_FAN (#xA0), cull=0, identity XF mtx 0 -> [0..16]x[0..16] bg ===
        (gx-draw-hdr-insns #xA0 4)
        (gx-idx16-pc-insns 0 0)
        (gx-idx16-pc-insns 1 0)
        (gx-idx16-pc-insns 2 0)
        (gx-idx16-pc-insns 3 0)
        ;; === Pass 2: GENMODE cull=1 (back-face cull: area<0 culled) ===
        (gx-bp-insns #x00 #x004010)
        ;; Pass 2a: CCW red triangle over (4,4) -> CULLED
        (gx-draw-hdr-insns #x90 3)
        (gx-idx16-pc-insns 4 1)
        (gx-idx16-pc-insns 5 1)
        (gx-idx16-pc-insns 6 1)
        ;; Pass 2b: CW green triangle over (12,4) -> ACCEPTED
        (gx-draw-hdr-insns #x90 3)
        (gx-idx16-pc-insns 7 2)
        (gx-idx16-pc-insns 8 2)
        (gx-idx16-pc-insns 9 2)
        ;; === Pass 3: XF Position Matrix 0 translate tx=+8.0f (41000000h), ty=+8.0f (41000000h) ===
        (gx-xf-insns #x0003 #x41000000)
        (gx-xf-insns #x0007 #x41000000)
        ;; Re-draw local [0..8]x[0..8] CW TRIANGLE_FAN -> translated to [8..16]x[8..16] orange
        (gx-draw-hdr-insns #xA0 4)
        (gx-idx16-pc-insns 10 3)
        (gx-idx16-pc-insns 11 3)
        (gx-idx16-pc-insns 12 3)
        (gx-idx16-pc-insns 13 3)
        ;; Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) without clear (BP #x52 = 004003h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0287h & PE_FINISH
        (gx-bp-insns #x48 #x000287)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok (0287h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x14 14)                    ; [5114h] = pi_pe (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 14)    ; [5110h] = pe_sr_post (0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x18 14)    ; [5118h] = cp_sr (000Ch)
          ;; Peek all 4 EFB quadrant pixels (ori avoids lwz sign-extend for offsets >= 8000h)
          (lis 22 #xC800)
          (lwz 21 #x4010 22) (stw 21 #x1C 14) ; [511Ch] = tl_px @ (4,4)   (FF2080E0h)
          (lwz 7 #x4030 22) (stw 7 #x20 14)   ; [5120h] = tr_px @ (12,4)  (FF20E040h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x24 14)       ; [5124h] = bl_px @ (4,12)  (FF2080E0h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 23 0 22) (stw 23 #x28 14)     ; [5128h] = br_px @ (12,12) (FFE0A020h)
          ;; Read XFB0[0]
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x2C 14)       ; [512Ch] = xfb0 (6FB86F4Fh)
          ;; Store (tl_px, br_px) LE into digest input buffer [6400h..6407h]
          (li 8 #x00) (stwbrx 21 17 8)
          (li 8 #x04) (stwbrx 23 17 8)

          ;; === Round 2: IOS_IOCTL /dev/stm/immediate 6002h (send tl_px) @ 6040h ===
          (lis 3 #xCD00)
          (addi 22 16 #x40)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 8) (li 8 #x08) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6002) (li 8 #x0C) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6400) (li 8 #x10) (stwbrx 6 22 8)
          (li 6 4) (li 8 #x14) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 8) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r2
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r2)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0287) (cmpw 7 9) (bne fail)

          ;; === Round 3: IOS_IOCTL /dev/stm/immediate 6002h (send br_px) @ 6080h ===
          (lis 3 #xCD00)
          (addi 22 16 #x80)
          (li 6 6) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 8) (li 8 #x08) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6002) (li 8 #x0C) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6404) (li 8 #x10) (stwbrx 6 22 8)
          (li 6 4) (li 8 #x14) (stwbrx 6 22 8)
          (lis 6 #x0000) (ori 6 6 #x6480) (li 8 #x18) (stwbrx 6 22 8)
          (li 6 8) (li 8 #x1C) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r3
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r3)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0287) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches tl_px ^ br_px
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x30 14)                    ; [5130h] = ack_combined
          (xor 6 21 23)
          (cmpw 7 6) (bne fail)

          ;; === Round 4: IOS_CLOSE fd=8 @ 60C0h ===
          (lis 3 #xCD00)
          (addi 22 16 #xC0)
          (li 6 2) (li 8 #x00) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 22 8)
          (li 6 8) (li 8 #x08) (stwbrx 6 22 8)
          (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
          (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3)
          (li 6 #x11) (stw 6 4 3)
          wait_r4
          (li 8 #x04) (lwbrx 7 15 8) (cmpwi 7 0) (beq wait_r4)
          (li 8 #x00) (lwbrx 7 15 8) (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (li 8 #x04) (lwbrx 7 22 8) (cmpwi 7 0) (bne fail)

          ;; Final register & GX INDEX16 / TRIANGLE_FAN / culling / XF matrix assertions
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0287) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFF20) (ori 9 9 #xE040) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFFE0) (ori 9 9 #xA020) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0287h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0287)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0287)
          (stw 9 #x10 15)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 65536 4)

(let* ((tl (sys.gc::gc-read32 #x0000511C))
       (tr (sys.gc::gc-read32 #x00005120))
       (bl (sys.gc::gc-read32 #x00005124))
       (br (sys.gc::gc-read32 #x00005128)))
  (format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
          (mem1-read32-le #x00005000)
          (mem1-read32-le #x00005004)
          (mem1-read32-le #x00005008)
          (mem1-read32-le #x0000500C))
  (format t "gx-fan: tl ~8,'0X tr ~8,'0X bl ~8,'0X br ~8,'0X cull ~D xfmtx ~D~%"
          tl tr bl br
          (if (and (= tl bl) (/= tr tl)) 1 0)
          (if (and (= tl bl) (/= br tl) (/= br tr)) 1 0)))
(format t "gx-xfb: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X xfb ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118)
        (sys.gc::gc-read32 #x0000512C))
(format t "stm-sync: tl ~8,'0X br ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x00005130)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x00005130)) 1 0))
(format t "ipc-summary: rounds ~D open ~D ioctl ~D close ~D last ~D reply ~8,'0X fd-open ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00004000)
        (mem1-read32-le #x0000501C)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
