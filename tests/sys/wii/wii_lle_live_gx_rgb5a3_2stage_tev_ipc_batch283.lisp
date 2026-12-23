;;;; wii_lle_live_gx_rgb5a3_2stage_tev_ipc_batch283.lisp - Wii LLE Batch 283:
;;;; Live Dual-CPU Broadway GX RGB5A3 Texture Mapping (4x4 RGB5A3 32-byte tiled texture in MEM1 @ 00120000h:
;;;; 16-bit BE texels mixing opaque RGB555 bit15=1 and translucent A3RGB4 bit15=0, TX_SETIMAGE0 BP #x88 fmt=5),
;;;; 2-Stage TEV Pipeline (GENMODE BP #x00 = 000411h: Stage 0 BP #xC0/#xC1 TEXC * RASC & TEXA -> PREV;
;;;; Stage 1 BP #xC2/#xC3 PREV + K0 -> PREV with KSEL0 BP #xF6 = 030004h, K0 BP #xE0/#xE1 = 8FF020h/830010h),
;;;; Linear Ortho Fog (BP #xEE=0, #xF1=5BE800h fsel=2 proj=1 c=-0.25 -> f=0.25, #xF2=204060h),
;;;; Alpha Blending (BP #x41 = 0004B9h, SRC_ALPHA/INV_SRC_ALPHA) over a solid background pass,
;;;; EFB->XFB0 Copy + PE_TOKEN (#x0283) / PE_FINISH + Starlet Mini-IOS /dev/stm/immediate IPC.
;;;;
;;;;   - Pass 1 (solid background quad, 1 TEV stage, fog off, blend off BP #x41 = 000018h, TEV0 = RASC/RASA):
;;;;       * bg vertex color = 204080FFh -> EFB = FF204080h.
;;;;   - 4x4 RGB5A3 texture (format 5, single 32-byte 4x4 tile written by Broadway to MEM1 00120000h):
;;;;       * Top-left     (x=0..1, y=0..1): F110h (RGB555 opaque -> E7,42,84,FF) -> S0 AE2121FF -> S1 CE5131FF -> fog A34D3DFF -> blend FFA34D3Dh
;;;;       * Top-right    (x=2..3, y=0..1): 44E6h (A3RGB4 alpha=4 -> 44,EE,66,92) -> S0 33781A92 -> S1 53A82A92 -> fog 468E3892 -> blend FF356C56h
;;;;       * Bottom-left  (x=0..1, y=2..3): 268Fh (A3RGB4 alpha=2 -> 66,88,FF,49) -> S0 4D454049 -> S1 6D755049 -> fog 5A685449 -> blend FF304B73h
;;;;       * Bottom-right (x=2..3, y=2..3): FEC4h (RGB555 opaque -> FF,B5,21,FF) -> S0 C05B08FF -> S1 E08B18FF -> fog B0782AFF -> blend FFB0782Ah
;;;;   - Pass 2 (textured quad, 2 TEV stages, RASC modulator = C08040FFh, K0 = 203010FFh, fog f=0.25 -> 204060h, blend on BP #x41 = 0004B9h):
;;;;       * BP #x00 (GENMODE)      = 000411h (1 tex, 1 col, num_tev=1 -> 2 stages).
;;;;       * BP #x80 (TX_SETMODE0)  = 000000h (clamp S/T, nearest mag filter).
;;;;       * BP #x88 (TX_SETIMAGE0) = 500C03h (fmt=5 RGB5A3, w-1=3, h-1=3).
;;;;       * BP #x94 (TX_SETIMAGE3) = 009000h (PA 00120000h >> 5).
;;;;       * BP #x30/#x31 (SU_SSIZE0/TSIZE0) = 000003h (size-1=3).
;;;;       * BP #x28 (TREF0) = 000040h (stage 0 enable=1, texcoord=0, texmap=0, chan=0; stage 1 disabled).
;;;;       * BP #xE0/#xE1 (K0 reg, bit 23 set) = 8FF020h / 830010h (R=20h, G=30h, B=10h, A=FFh).
;;;;       * BP #xF6/#xF7 (KSEL0/1 + swap0) = 030004h / 00000Eh (stage 1 kc=12 -> K0).
;;;;       * BP #xC0 (TEV0_COLOR) = 08F8AFh (a=ZERO, b=TEXC, c=RASC, d=ZERO, clamp=1 => TEXC * RASC -> PREV).
;;;;       * BP #xC1 (TEV0_ALPHA) = 08FFC0h (d=TEXA, clamp=1 -> PREV.a).
;;;;       * BP #xC2 (TEV1_COLOR) = 08EFF0h (a=KONST, b=ZERO, c=ZERO, d=CPREV, clamp=1 => PREV + K0 -> PREV).
;;;;       * BP #xC3 (TEV1_ALPHA) = 08FF80h (d=APREV, clamp=1 -> PREV.a).
;;;;       * BP #xEE=000000h, #xF1=5BE800h (fsel=2 linear, proj=1 ortho, c=-0.25 -> f=0.25), #xF2=204060h.
;;;;       * XF #x103F=1, #x1040=00000280h (regular, src=TEX0), #x1018=0 (tmi0=0).
;;;;       * CP #x50=00002200h, #x60=00000001h (tex0 direct), #x70=00E14007h (tex0 s16 ST shift=0).
;;;;   - Peek all 4 EFB quadrant pixels:
;;;;       * (4,4)   = FFA34D3Dh (tl_px)
;;;;       * (12,4)  = FF356C56h (tr_px)
;;;;       * (4,12)  = FF304B73h (bl_px)
;;;;       * (12,12) = FFB0782Ah (br_px)
;;;;   - Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) with BP #x52 = 004003h (no copy clear):
;;;;       * XFB0[0] = 676C67A7h (YUYV of top-left pixel A34D3Dh).
;;;;   - Emit PE_TOKEN=0283h & PE_FINISH, set VI_TFBL=00100000h, send (tl_px, br_px)
;;;;     digest to Starlet over IPC (/dev/stm/immediate, fd=8, 4 rounds:
;;;;     OPEN / IOCTL tl / IOCTL br / CLOSE).
;;;;   - Starlet verifies & replies with ACK (5A5A0283h) + combined XOR (00133517h),
;;;;     and Broadway stamps verify=600D0283h into MEM1[4010h].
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

(defun gx-vtx-uv-r20-insns (x y z s tt)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)
    (li 4 ,s) (sth 4 0 18)
    (li 4 ,tt) (sth 4 0 18)))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0283h pass / DEAD0283h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070283h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: tl_px        (FFA34D3Dh)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: br_px        (FFB0782Ah)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (00133517h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0283h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl      (00100000h)   +1Ch: tl_px        (FFA34D3Dh)
;;;     +04h: vi_dcr       (0005h)       +20h: tr_px        (FF356C56h)
;;;     +08h: pe_sr        (000Fh)       +24h: bl_px        (FF304B73h)
;;;     +0Ch: pe_tok       (0283h)       +28h: br_px        (FFB0782Ah)
;;;     +10h: pe_sr_post   (0003h)       +2Ch: xfb0         (676C67A7h)
;;;     +14h: pi_pe        (0600h)       +30h: ack_combined (00133517h)
;;;     +18h: cp_sr        (000Ch)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: tl_px, br_px)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0283h, tl_px ^ br_px)
;;;   00100000h: XFB0 (display copy target)
;;;   00120000h: 4x4 RGB5A3 GX tiled texture (32 bytes: 16-bit big-endian texels)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX telemetry (5100h),
;; IPC/digest buffers (6000h..64FFh), XFB0 target (100000h), and texture memory (120000h).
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
(dotimes (i 16)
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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0283))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070283h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070283))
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
;;      r21=tl_px(FFA34D3Dh), r23=br_px(FFB0782Ah).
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

          ;; === Write 4x4 RGB5A3 tiled texture (32 bytes, 16-bit BE texels) to MEM1 PA 00120000h ===
          ;;     Row 0: F110 F110  44E6 44E6   Row 1: F110 F110  44E6 44E6
          ;;     Row 2: 268F 268F  FEC4 FEC4   Row 3: 268F 268F  FEC4 FEC4
          (lis 22 #x8012)
          (lis 4 #xF110) (ori 4 4 #xF110) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #x44E6) (ori 4 4 #x44E6) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #x268F) (ori 4 4 #x268F) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #xFEC4) (ori 4 4 #xFEC4) (stw 4 #x14 22) (stw 4 #x1C 22)

          ;; === Configure VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = vi_dcr
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)      ; PE_SR enable token & finish IRQs
          ;; Pass 1 solid background color = 204080FFh
          (lis 20 #x2040) (ori 20 20 #x80FF))
        ;; Identity position/tex0 matrix 0 (XF 0..11) + pos/tex0 mtx index 0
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
        ;; Color channel 0: unlit vertex color; 1 texgen (regular, src=TEX0, dualtex off)
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 1)
        (gx-xf-insns #x1040 #x00000280)
        ;; BP scissor offset (0,0), scissor [0..15]x[0..15], GENMODE (1 tex, 1 col, 1 TEV stage for Pass 1)
        ;; ZMODE = LEQUAL + ZUPDATE (000017h), CMODE0 = 000018h (blend off, color+alpha update)
        ;; ALPHAFUNC = 3F0000h (ALWAYS AND ALWAYS), FOG = 0 (off for Pass 1)
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000011)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF1 #x000000)
        (gx-bp-insns #xF3 #x3F0000)
        ;; Texture unit 0: clamp S/T, nearest mag, 4x4 RGB5A3 (fmt=5), base PA 00120000h >> 5 = 009000h
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x500C03)
        (gx-bp-insns #x94 #x009000)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        ;; TREF0: stage 0 enable=1, texcoord=0, texmap=0, chan=0; stage 1 disabled
        (gx-bp-insns #x28 #x000040)
        ;; K0 constant color (bit 23 set): R=20h, G=30h, B=10h, A=FFh
        (gx-bp-insns #xE0 #x8FF020)
        (gx-bp-insns #xE1 #x830010)
        ;; KSEL0/1 + swap table 0 identity; stage 1 kc = 12 (K0 RGB)
        (gx-bp-insns #xF6 #x030004)
        (gx-bp-insns #xF7 #x00000E)
        ;; Pass 1 TEV0: output RASC / RASA directly (solid background)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; === Pass 1: Draw solid background 16x16 quad (bg = 204080FFh) ===
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 80 0 0)
        (gx-vtx-uv-r20-insns 16 0 80 1 0)
        (gx-vtx-uv-r20-insns 16 16 80 1 1)
        (gx-vtx-uv-r20-insns 0 16 80 0 1)
        ;; === Pass 2: 2-stage TEV (Stage 0: TEXC*RASC, Stage 1: PREV+K0) + linear ortho fog + alpha blend ===
        ;; GENMODE: 1 tex, 1 col, num_tev=1 (2 stages) -> 000411h
        (gx-bp-insns #x00 #x000411)
        ;; CMODE0: blend_en=1, SRC_ALPHA (4) / INV_SRC_ALPHA (5), color+alpha update -> 0004B9h
        (gx-bp-insns #x41 #x0004B9)
        ;; Stage 0: TEV0_COLOR = 08F8AFh (TEXC * RASC -> PREV), TEV0_ALPHA = 08FFC0h (TEXA -> PREV.a)
        (gx-bp-insns #xC0 #x08F8AF)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; Stage 1: TEV1_COLOR = 08EFF0h (KONST + CPREV -> PREV), TEV1_ALPHA = 08FF80h (APREV -> PREV.a)
        (gx-bp-insns #xC2 #x08EFF0)
        (gx-bp-insns #xC3 #x08FF80)
        ;; Linear ortho fog: a=0.0, c=-0.25 (f20 BE800h), fsel=2, proj=1 -> f=0.25, fog color = 204060h
        (gx-bp-insns #xEE #x000000)
        (gx-bp-insns #xF1 #x5BE800)
        (gx-bp-insns #xF2 #x204060)
        ;; Pass 2 vertex color modulator RASC = C08040FFh
        '((lis 20 #xC080) (ori 20 20 #x40FF))
        ;; Draw textured 16x16 quad (0,0)-(16,0)-(16,16)-(0,16) at z=80, UV (0,0)-(1,0)-(1,1)-(0,1)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 80 0 0)
        (gx-vtx-uv-r20-insns 16 0 80 1 0)
        (gx-vtx-uv-r20-insns 16 16 80 1 1)
        (gx-vtx-uv-r20-insns 0 16 80 0 1)
        ;; Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) without clear (BP #x52 = 004003h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0283h & PE_FINISH
        (gx-bp-insns #x48 #x000283)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok (0283h)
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
          (lwz 21 #x4010 22) (stw 21 #x1C 14) ; [511Ch] = tl_px @ (4,4)   (FFA34D3Dh)
          (lwz 7 #x4030 22) (stw 7 #x20 14)   ; [5120h] = tr_px @ (12,4)  (FF356C56h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x24 14)       ; [5124h] = bl_px @ (4,12)  (FF304B73h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 23 0 22) (stw 23 #x28 14)     ; [5128h] = br_px @ (12,12) (FFB0782Ah)
          ;; Read XFB0[0]
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x2C 14)       ; [512Ch] = xfb0 (676C67A7h)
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0283) (cmpw 7 9) (bne fail)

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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0283) (cmpw 7 9) (bne fail)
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

          ;; Final register & GX RGB5A3 2-stage TEV + fog + blend telemetry assertions
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0283) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFFA3) (ori 9 9 #x4D3D) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFF35) (ori 9 9 #x6C56) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #xFF30) (ori 9 9 #x4B73) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFFB0) (ori 9 9 #x782A) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #x676C) (ori 9 9 #x67A7) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0283h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0283)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0283)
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
  (format t "gx-tex: tl ~8,'0X tr ~8,'0X bl ~8,'0X br ~8,'0X distinct ~D~%"
          tl tr bl br
          (if (and (/= tl tr) (/= tl bl) (/= tl br) (/= tr bl) (/= tr br) (/= bl br)) 1 0)))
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
