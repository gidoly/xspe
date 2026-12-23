;;;; wii_lle_live_gx_3d_rtt_lighting_multitex_grand_milestone_batch295.lisp - Wii LLE Batch 295 (Grand Milestone):
;;;; Unified Broadway GX 3D Rendering Suite (EFB->TEX RTT + XF Hardware Lighting & Normals +
;;;; Multi-Texturing TEXMAP0/TEXMAP1 2-Stage TEV + Perspective 3D Projection & Viewport +
;;;; Double-Buffer XFB0/XFB1) + Starlet Mini-IOS /dev/stm/immediate IPC:
;;;;   - Starlet Boot & Mini-IOS (marker B0070295h, ACK 5A5A0295h):
;;;;       * Releases Broadway via HW_RESETS before unlocking HW_AHBPROT (0 -> FFFFFFFFh).
;;;;       * Services 4 IPC rounds on /dev/stm/immediate (fd=8):
;;;;         OPEN -> IOCTL(f0_digest) -> IOCTL(f1_digest) -> CLOSE.
;;;;   - Frame 0 (EFB->TEX RTT + XF Hardware Lighting & Normals + EFB->XFB0 Copy-Clear):
;;;;       * Pass 0.1: Draw 4-quadrant scene [0..4)x[0..4) -> EFB->TEX copy (BP #x52=000863h,
;;;;                   RGBA8 + copy-clear FF102030h) into MEM1 PA 00120000h, verify cleared
;;;;                   (0,0)=FF102030h and copied words (FFE0FFE0h/20402040h), then re-sample
;;;;                   PA 00120000h onto [0..16]x[0..16] -> rtt-tl=FFE02040h, rtt-br=FFF0B010h.
;;;;       * Pass 0.2: PE_ZMODE=ALWAYS (BP #x40=00001Fh), Light 0 (XF #x0603/#x060D..#x060F),
;;;;                   AMBIENT0, MATCOLOR0, CHAN0_CTRL=000106h, draw 4 lit quads with NRM
;;;;                   (dot=1.0, dot=0.5, dot=-1.0 clamped, updated material dot=1.0)
;;;;                   -> lt=FFC59D78h/FF706050h/FF1C2428h/FF68A985h.
;;;;       * EFB (8x8 @ 2,2) -> XFB0 (00100000h) WITH copy-clear (BP #x52=004803h, clr=FF102030h):
;;;;         XFB0[0]=9E6A9E94h, post-clear EFB (4,4)=FF102030h (cleared=1).
;;;;       * PE_TOKEN=0295h & PE_FINISH, PI_INTSR PE bits 0600h, W1C PE_SR 000Fh->0003h, CP_SR 000Ch.
;;;;       * Sync f0_digest = rtt_tl ^ rtt_br ^ lt_tl ^ lt_br ^ xfb0 ^ 0295h = 9ED738ACh to Starlet.
;;;;   - Frame 1 (Multi-Texturing TEXMAP0 RGB565 + TEXMAP1 RGBA8 2-Stage TEV +
;;;;              Perspective 3D Projection & Viewport + EFB->XFB1 + VI_TFBL Swap):
;;;;       * Disable lighting (CHAN0_CTRL=0), set PE_ZMODE=ALWAYS (BP #x40=00001Fh).
;;;;       * Pass 1.1: Bind RGB565 @ PA 00121000h (TEXMAP0) & RGBA8 @ PA 00122000h (TEXMAP1),
;;;;                   2-stage TEV lerp(TEX0, TEX1, TEX1.a) with mirrored TEXCOORD1
;;;;                   -> mt=FFF39151h/FF9994C9h/FFE0A040h/FFDFBF59h.
;;;;       * Pass 1.2: Perspective projection XF #x1020..#x1026 (near=1, far=17) & viewport
;;;;                   XF #x101A..#x101F (wd=8, ht=-8, xorig=350, yorig=350), restore BP #x00=000010h,
;;;;                   TREF0=0, TEV0=RASC. PE_ZMODE=ALWAYS for Far quad (z=-4), then
;;;;                   PE_ZMODE=LEQUAL+ZUPDATE (000017h) for Near quad (z=-2) and Behind quad (z=-8,
;;;;                   Z-rejected) -> c22/c14=FF3060C0h, m88/m66=FFE08020h.
;;;;       * EFB (8x8 @ 2,2) -> XFB1 (00200000h, no clear): XFB1[0]=60B16064h != XFB0[0]=9E6A9E94h.
;;;;       * Swap VI_TFBL = 00200000h, PE_TOKEN=0296h & PE_FINISH, sync f1_digest = 604DAC1Ah.
;;;;       * Starlet replies ACK=5A5A0295h + combined XOR = FE9A94B6h; Broadway verifies & closes fd=8.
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

(defun gx-vtx-nrm-insns (x y z nx ny nz)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (li 4 ,(logand nx #xFF)) (stb 4 0 18)
    (li 4 ,(logand ny #xFF)) (stb 4 0 18)
    (li 4 ,(logand nz #xFF)) (stb 4 0 18)))

(defun gx-vtx-2uv-r20-insns (x y z s0 tt0 s1 tt1)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)
    (li 4 ,s0) (sth 4 0 18)
    (li 4 ,tt0) (sth 4 0 18)
    (li 4 ,s1) (sth 4 0 18)
    (li 4 ,tt1) (sth 4 0 18)))

(defun gx-vtx-col-insns (x y z rgba)
  (let ((hi (logand (ash rgba -16) #xFFFF))
        (lo (logand rgba #xFFFF)))
    `((li 4 ,x) (sth 4 0 18)
      (li 4 ,y) (sth 4 0 18)
      (li 4 ,z) (sth 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0295h pass / DEAD0295h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070295h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: f0_digest    (9ED738ACh)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: f1_digest    (604DAC1Ah)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (FE9A94B6h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0295h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl0     (00100000h)   +48h: f0_digest    (9ED738ACh)
;;;     +04h: vi_dcr       (0005h)       +4Ch: vi_tfbl1     (00200000h)
;;;     +08h: pe_sr0       (000Fh)       +50h: pe_sr1       (000Fh)
;;;     +0Ch: pe_tok0      (0295h)       +54h: pe_tok1      (0296h)
;;;     +10h: pe_sr0_post  (0003h)       +58h: pe_sr1_post  (0003h)
;;;     +14h: pi_pe0       (0600h)       +5Ch: pi_pe1       (0600h)
;;;     +18h: cp_sr        (000Ch)       +60h: mt_tl        (FFF39151h)
;;;     +1Ch: clr_px_rtt   (FF102030h)   +64h: mt_tr        (FF9994C9h)
;;;     +20h: tex_w0       (FFE0FFE0h)   +68h: mt_bl        (FFE0A040h)
;;;     +24h: tex_w8       (20402040h)   +6Ch: mt_br        (FFDFBF59h)
;;;     +28h: rtt_tl       (FFE02040h)   +70h: p_c22        (FF3060C0h)
;;;     +2Ch: rtt_br       (FFF0B010h)   +74h: p_c14        (FF3060C0h)
;;;     +30h: lt_tl        (FFC59D78h)   +78h: p_m88        (FFE08020h)
;;;     +34h: lt_tr        (FF706050h)   +7Ch: p_m66        (FFE08020h)
;;;     +38h: lt_bl        (FF1C2428h)   +80h: xfb1         (60B16064h)
;;;     +3Ch: lt_br        (FF68A985h)   +84h: xfb0_after   (9E6A9E94h)
;;;     +40h: clr_px_f0    (FF102030h)   +88h: f1_digest    (604DAC1Ah)
;;;     +44h: xfb0         (9E6A9E94h)   +8Ch: ack_combined (FE9A94B6h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: f0_digest, f1_digest)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0295h, f0_digest ^ f1_digest)
;;;   00100000h: XFB0 (Frame 0 display copy target)
;;;   00120000h: EFB->TEX RTT RGBA8 4x4 target & texture (Pass 0.1)
;;;   00121000h: 4x4 RGB565 texture (Pass 1.1 TEXMAP0)
;;;   00122000h: 4x4 RGBA8 texture (Pass 1.1 TEXMAP1)
;;;   00200000h: XFB1 (Frame 1 display copy target)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX telemetry (5100h),
;; IPC/digest buffers (6000h..64FFh), XFB0/XFB1 (100000h, 200000h), and texture slots.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 40)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00200000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00120000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00121000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00122000 (ash i 2)) 0))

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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0295))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070295h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070295))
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
;;      r21=f0_digest(9ED738ACh), r23=f1_digest(604DAC1Ah).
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

          ;; === Configure VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl0
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = vi_dcr
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22))     ; PE_SR enable token & finish IRQs

        ;; =====================================================================
        ;; FRAME 0: Pass 0.1 (EFB->TEX RTT) + Pass 0.2 (XF Hardware Lighting)
        ;;          + EFB->XFB0 Copy-Clear
        ;; =====================================================================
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
        ;; BP scissor offset (0,0), scissor [0..15]x[0..15], GENMODE (1 tex, 1 col, 1 TEV stage)
        ;; ZMODE = LEQUAL + ZUPDATE (000017h), CMODE0 = 000018h (blend off, color+alpha update)
        ;; ALPHAFUNC = 3F0000h (ALWAYS AND ALWAYS)
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000011)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        ;; TREF0: enable=1, texcoord=0, texmap=0, chan=0
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        ;; TEV0: output RASC / RASA directly (solid quadrant colors)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; --- Pass 0.1a: Render 4 distinct solid quads covering [0..4)x[0..4) ---
        ;; TL [0,2)x[0,2): E02040FFh
        '((lis 20 #xE020) (ori 20 20 #x40FF)
          (li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 80 0 0)
        (gx-vtx-uv-r20-insns 2 0 80 1 0)
        (gx-vtx-uv-r20-insns 2 2 80 1 1)
        (gx-vtx-uv-r20-insns 0 2 80 0 1)
        ;; TR [2,4)x[0,2): 20D050FFh
        '((lis 20 #x20D0) (ori 20 20 #x50FF)
          (li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 2 0 80 0 0)
        (gx-vtx-uv-r20-insns 4 0 80 1 0)
        (gx-vtx-uv-r20-insns 4 2 80 1 1)
        (gx-vtx-uv-r20-insns 2 2 80 0 1)
        ;; BL [0,2)x[2,4): 1848F0FFh
        '((lis 20 #x1848) (ori 20 20 #xF0FF)
          (li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 2 80 0 0)
        (gx-vtx-uv-r20-insns 2 2 80 1 0)
        (gx-vtx-uv-r20-insns 2 4 80 1 1)
        (gx-vtx-uv-r20-insns 0 4 80 0 1)
        ;; BR [2,4)x[2,4): F0B010FFh
        '((lis 20 #xF0B0) (ori 20 20 #x10FF)
          (li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 2 2 80 0 0)
        (gx-vtx-uv-r20-insns 4 2 80 1 0)
        (gx-vtx-uv-r20-insns 4 4 80 1 1)
        (gx-vtx-uv-r20-insns 2 4 80 0 1)

        ;; EFB->TEX Copy (4x4 @ 0,0 -> MEM1 PA 00120000h, RGBA8 fmt=6, clear bit 11=1)
        ;; Copy-clear color: ARGB FF102030h (BP #x4F = 00FF10h, BP #x50 = 002030h, BP #x51 = FFFFFFh)
        (gx-bp-insns #x49 #x000000)
        (gx-bp-insns #x4A #x000C03)
        (gx-bp-insns #x4B #x009000)
        (gx-bp-insns #x4D #x000002)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x4F #x00FF10)
        (gx-bp-insns #x50 #x002030)
        (gx-bp-insns #x51 #xFFFFFF)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x000863)

        ;; Verify EFB (0,0) cleared to FF102030h and read copied RGBA8 tile words @ MEM1 00120000h
        '((lis 22 #xC800)
          (lwz 7 0 22) (stw 7 #x1C 14)       ; [511Ch] = clr_px_rtt (FF102030h)
          (lis 22 #x8012)
          (lwz 7 #x00 22) (stw 7 #x20 14)    ; [5120h] = tex_w0 (FFE0FFE0h, AR pair)
          (lwz 7 #x20 22) (stw 7 #x24 14))   ; [5124h] = tex_w8 (20402040h, GB pair)

        ;; --- Pass 0.1b: Bind MEM1 PA 00120000h as Texture Unit 0 (4x4 RGBA8) & re-sample ---
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x600C03)
        (gx-bp-insns #x94 #x009000)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; White vertex color (unused by TEV TEXC output)
        '((lis 20 #xFFFF) (ori 20 20 #xFFFF)
          (li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        ;; Full 16x16 textured quad (0,0)-(16,0)-(16,16)-(0,16) at z=80, UV (0,0)-(1,0)-(1,1)-(0,1)
        (gx-vtx-uv-r20-insns 0 0 80 0 0)
        (gx-vtx-uv-r20-insns 16 0 80 1 0)
        (gx-vtx-uv-r20-insns 16 16 80 1 1)
        (gx-vtx-uv-r20-insns 0 16 80 0 1)

        ;; Save rtt_tl @ (4,4) and rtt_br @ (12,12) (ori avoids lwz sign-extend for C030h)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x28 14)   ; [5128h] = rtt_tl (FFE02040h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x2C 14))      ; [512Ch] = rtt_br (FFF0B010h)

        ;; --- Pass 0.2: XF Hardware Lighting & Normals ---
        ;; Light 0 (XF #x0603/#x060D..#x060F): warm color C0A080FFh, direction (0.0, 0.0, 1.0)
        (gx-xf-insns #x0603 #xC0A080FF)
        (gx-xf-insns #x060D #x00000000)
        (gx-xf-insns #x060E #x00000000)
        (gx-xf-insns #x060F #x3F800000)
        ;; Color channel 0: XF hardware lighting enabled, Light 0, clamped diffuse (diff-fn=2)
        ;; AMBIENT0=203040FFh, MATCOLOR0=E0C0A0FFh, CHAN0_CTRL=000106h
        (gx-xf-insns #x1009 1)
        (gx-xf-insns #x100A #x203040FF)
        (gx-xf-insns #x100C #xE0C0A0FF)
        (gx-xf-insns #x100E #x00000106)
        (gx-xf-insns #x1010 #x00000000)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 0)
        ;; GENMODE (0 tex, 1 col, 1 TEV stage), PE_ZMODE = ALWAYS + ZUPDATE (00001Fh)
        (gx-bp-insns #x00 #x000010)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x28 #x000000)
        ;; TEV0: output RASC / RASA directly (hardware-lit channel 0)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO = 0A00h (direct POS + direct NRM), VCD_HI = 0, VAT0_A = 00000407h
        (gx-cp-insns #x50 #x00000A00)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00000407)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; Quad 1 (TL [0..8)x[0..8)): NRM=(0,0,+64) -> dot=1.0 -> RGBA C59D78FFh
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-insns 0 0 80 0 0 64)
        (gx-vtx-nrm-insns 8 0 80 0 0 64)
        (gx-vtx-nrm-insns 8 8 80 0 0 64)
        (gx-vtx-nrm-insns 0 8 80 0 0 64)

        ;; Quad 2 (TR [8..16)x[0..8)): NRM=(0,0,+32) -> dot=0.5 -> RGBA 706050FFh
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-insns 8 0 80 0 0 32)
        (gx-vtx-nrm-insns 16 0 80 0 0 32)
        (gx-vtx-nrm-insns 16 8 80 0 0 32)
        (gx-vtx-nrm-insns 8 8 80 0 0 32)

        ;; Quad 3 (BL [0..8)x[8..16)): NRM=(0,0,-64) -> dot=-1.0 clamped -> RGBA 1C2428FFh
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-insns 0 8 80 0 0 -64)
        (gx-vtx-nrm-insns 8 8 80 0 0 -64)
        (gx-vtx-nrm-insns 8 16 80 0 0 -64)
        (gx-vtx-nrm-insns 0 16 80 0 0 -64)

        ;; Quad 4 (BR [8..16)x[8..16)): update AMBIENT0=102030FFh, MATCOLOR0=80E0C0FFh
        ;; NRM=(0,0,+64) -> dot=1.0 -> RGBA 68A985FFh
        (gx-xf-insns #x100A #x102030FF)
        (gx-xf-insns #x100C #x80E0C0FF)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-insns 8 8 80 0 0 64)
        (gx-vtx-nrm-insns 16 8 80 0 0 64)
        (gx-vtx-nrm-insns 16 16 80 0 0 64)
        (gx-vtx-nrm-insns 8 16 80 0 0 64)

        ;; Save all 4 lit EFB quadrant pixels before EFB->XFB0 copy-clear
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x30 14)   ; [5130h] = lt_tl @ (4,4)   (FFC59D78h)
          (lwz 7 #x4030 22) (stw 7 #x34 14)   ; [5134h] = lt_tr @ (12,4)  (FF706050h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x38 14)       ; [5138h] = lt_bl @ (4,12)  (FF1C2428h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x3C 14))      ; [513Ch] = lt_br @ (12,12) (FF68A985h)

        ;; Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) WITH copy-clear (BP #x52 = 004803h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x4F #x00FF10)
        (gx-bp-insns #x50 #x002030)
        (gx-bp-insns #x51 #xFFFFFF)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004803)
        ;; Emit PE_TOKEN=0295h & PE_FINISH
        (gx-bp-insns #x48 #x000295)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr0 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok0 (0295h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x14 14)                    ; [5114h] = pi_pe0 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 14)    ; [5110h] = pe_sr0_post (0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x18 14)    ; [5118h] = cp_sr (000Ch)
          ;; Verify post-clear EFB (4,4) = FF102030h and read XFB0[0]
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x40 14)   ; [5140h] = clr_px_f0 (FF102030h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x44 14)       ; [5144h] = xfb0 (9E6A9E94h)
          ;; Compute f0_digest = rtt_tl ^ rtt_br ^ lt_tl ^ lt_br ^ xfb0 ^ 0295h
          (lwz 21 #x28 14)
          (lwz 6 #x2C 14) (xor 21 21 6)
          (lwz 6 #x30 14) (xor 21 21 6)
          (lwz 6 #x3C 14) (xor 21 21 6)
          (lwz 6 #x44 14) (xor 21 21 6)
          (xori 21 21 #x0295)
          (stw 21 #x48 14)                   ; [5148h] = f0_digest (9ED738ACh)
          (li 8 #x00) (stwbrx 21 17 8)       ; [6400h] = f0_digest (LE)

          ;; =====================================================================
          ;; FRAME 1: Pass 1.1 (Multi-Texturing RGB565 + RGBA8 2-Stage TEV)
          ;;          + Pass 1.2 (Perspective 3D Projection & Viewport)
          ;;          + EFB->XFB1 + VI_TFBL Swap
          ;; =====================================================================
          ;; === Write Texture 0: 4x4 RGB565 (32 bytes, 16-bit BE) to MEM1 PA 00121000h ===
          (lis 22 #x8012) (ori 22 22 #x1000)
          (lis 4 #xE208) (ori 4 4 #xE208) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #x2690) (ori 4 4 #x2690) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #x241E) (ori 4 4 #x241E) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #xFDE4) (ori 4 4 #xFDE4) (stw 4 #x14 22) (stw 4 #x1C 22)

          ;; === Write Texture 1: 4x4 RGBA8 (64 bytes, AR pairs then GB pairs) to PA 00122000h ===
          (lis 22 #x8012) (ori 22 22 #x2000)
          ;; AR planes (+00..+1F)
          (lis 4 #xC0C0) (ori 4 4 #xC0C0) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #x80FF) (ori 4 4 #x80FF) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #x4080) (ori 4 4 #x4080) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #xFFE0) (ori 4 4 #xFFE0) (stw 4 #x14 22) (stw 4 #x1C 22)
          ;; GB planes (+20..+3F)
          (lis 4 #x80E0) (ori 4 4 #x80E0) (stw 4 #x20 22) (stw 4 #x28 22)
          (lis 4 #xE060) (ori 4 4 #xE060) (stw 4 #x24 22) (stw 4 #x2C 22)
          (lis 4 #xC0FF) (ori 4 4 #xC0FF) (stw 4 #x30 22) (stw 4 #x38 22)
          (lis 4 #xA040) (ori 4 4 #xA040) (stw 4 #x34 22) (stw 4 #x3C 22)
          ;; Vertex color (unused by TEV, kept white)
          (lis 20 #xFFFF) (ori 20 20 #xFFFF))

        ;; --- Pass 1.1: Multi-Texturing TEXMAP0 RGB565 + TEXMAP1 RGBA8 2-Stage TEV ---
        ;; Disable lighting (CHAN0_CTRL = 0); 2 texgens (TEX0=src5, TEX1=src6, dualtex off)
        (gx-xf-insns #x1009 1)
        (gx-xf-insns #x100E 0)
        (gx-xf-insns #x1010 0)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 2)
        (gx-xf-insns #x1040 #x00000280)
        (gx-xf-insns #x1041 #x00000300)
        ;; GENMODE = 000412h (2 texgens, 1 col, 2 TEV stages), PE_ZMODE = ALWAYS (00001Fh)
        (gx-bp-insns #x00 #x000412)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF1 #x000000)
        (gx-bp-insns #xF3 #x3F0000)
        ;; Texture unit 0: clamp S/T, nearest mag, 4x4 RGB565 (fmt=4), base PA 00121000h >> 5 = 009080h
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x400C03)
        (gx-bp-insns #x94 #x009080)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        ;; Texture unit 1: clamp S/T, nearest mag, 4x4 RGBA8 (fmt=6), base PA 00122000h >> 5 = 009100h
        (gx-bp-insns #x81 #x000000)
        (gx-bp-insns #x89 #x600C03)
        (gx-bp-insns #x95 #x009100)
        (gx-bp-insns #x32 #x000003)
        (gx-bp-insns #x33 #x000003)
        ;; TREF0: stage 0 (en=1, tc=0, map=0, chan=0) + stage 1 (en=1, tc=1, map=1, chan=0) -> 049040h
        (gx-bp-insns #x28 #x049040)
        ;; Swap table 0 identity (R=0, G=1, B=2, A=3)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        ;; Stage 0: TEV0_COLOR = 08FFF8h (TEXC -> PREV), TEV0_ALPHA = 08FFC0h (TEXA -> PREV.a)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; Stage 1: TEV1_COLOR = 08089Fh (lerp(CPREV, TEXC, TEXA) -> PREV), TEV1_ALPHA = 08FF80h (APREV)
        (gx-bp-insns #xC2 #x08089F)
        (gx-bp-insns #xC3 #x08FF80)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0/tex1 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000005)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000007)
        (gx-cp-insns #x90 #x00000000)
        ;; Draw multi-textured 16x16 quad: tex0=(0,0)-(1,0)-(1,1)-(0,1), tex1=(1,0)-(0,0)-(0,1)-(1,1)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-2uv-r20-insns 0 0 80 0 0 1 0)
        (gx-vtx-2uv-r20-insns 16 0 80 1 0 0 0)
        (gx-vtx-2uv-r20-insns 16 16 80 1 1 0 1)
        (gx-vtx-2uv-r20-insns 0 16 80 0 1 1 1)

        ;; Save all 4 multi-textured EFB quadrant pixels
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x60 14)   ; [5160h] = mt_tl @ (4,4)   (FFF39151h)
          (lwz 7 #x4030 22) (stw 7 #x64 14)   ; [5164h] = mt_tr @ (12,4)  (FF9994C9h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x68 14)       ; [5168h] = mt_bl @ (4,12)  (FFE0A040h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x6C 14))      ; [516Ch] = mt_br @ (12,12) (FFDFBF59h)

        ;; --- Pass 1.2: Perspective 3D Projection & Viewport + Z-Sorting ---
        ;; Perspective projection (XF #x1020..#x1026): p0=1.0, p1=0, p2=1.0, p3=0,
        ;; p4=-0.0625, p5=-1.0625, proj-type=0 (perspective, near=1.0, far=17.0)
        (gx-xf-insns #x1020 #x3F800000) (gx-xf-insns #x1021 #x00000000)
        (gx-xf-insns #x1022 #x3F800000) (gx-xf-insns #x1023 #x00000000)
        (gx-xf-insns #x1024 #xBD800000) (gx-xf-insns #x1025 #xBF880000)
        (gx-xf-insns #x1026 0)
        ;; Viewport (XF #x101A..#x101F): wd=8.0, ht=-8.0, zrange=16777215.0,
        ;; xorig=350.0 (342+8), yorig=350.0 (342+8), farz=16777215.0
        (gx-xf-insns #x101A #x41000000) (gx-xf-insns #x101B #xC1000000)
        (gx-xf-insns #x101C #x4B7FFFFF) (gx-xf-insns #x101D #x43AF0000)
        (gx-xf-insns #x101E #x43AF0000) (gx-xf-insns #x101F #x4B7FFFFF)
        ;; Color channel 0: vertex color directly (lighting off), 0 texgens
        (gx-xf-insns #x1009 1)
        (gx-xf-insns #x100E #x00000001)
        (gx-xf-insns #x1010 #x00000001)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 0)
        ;; Restore BP GENMODE=000010h, TREF0=0, TEV0=RASC/RASA
        (gx-bp-insns #x00 #x000010)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO = 2200h (direct POS + direct CLR0), VCD_HI = 0, VAT0_A = 00016007h
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00016007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; Far 3D Quad (z=-4) with PE_ZMODE = ALWAYS + ZUPDATE (00001Fh) to reset Z from Pass 1.1
        ;; w=4.0, sz=13369343 (CC00FFh), color=3060C0FFh (EFB FF3060C0h)
        (gx-bp-insns #x40 #x00001F)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-col-insns -4 4 -4 #x3060C0FF)
        (gx-vtx-col-insns 4 4 -4 #x3060C0FF)
        (gx-vtx-col-insns 4 -4 -4 #x3060C0FF)
        (gx-vtx-col-insns -4 -4 -4 #x3060C0FF)

        ;; Enable PE_ZMODE = LEQUAL + ZUPDATE (000017h) for Near & Behind quads
        (gx-bp-insns #x40 #x000017)
        ;; Near 3D Quad (z=-2): [-1,+1]x[-1,+1] -> center [4..12]x[4..12]
        ;; w=2.0, sz=8912896 (880000h), color=E08020FFh (EFB FFE08020h, closer Z wins!)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-col-insns -1 1 -2 #xE08020FF)
        (gx-vtx-col-insns 1 1 -2 #xE08020FF)
        (gx-vtx-col-insns 1 -1 -2 #xE08020FF)
        (gx-vtx-col-insns -1 -1 -2 #xE08020FF)

        ;; Behind-Far 3D Quad (z=-8): [-8,+8]x[-8,+8] -> full [0..16]x[0..16]
        ;; w=8.0, sz=15597567 (EE00FFh), color=FF00FFFFh (Z-rejected everywhere!)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-col-insns -8 8 -8 #xFF00FFFF)
        (gx-vtx-col-insns 8 8 -8 #xFF00FFFF)
        (gx-vtx-col-insns 8 -8 -8 #xFF00FFFF)
        (gx-vtx-col-insns -8 -8 -8 #xFF00FFFF)

        ;; Copy EFB (8x8 @ 2,2) -> XFB1 (00200000h) without clear (BP #x52 = 004003h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x010000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0296h & PE_FINISH
        (gx-bp-insns #x48 #x000296)
        (gx-bp-insns #x45 #x000002)
        '(;; Swap VI_TFBL = XFB1 (00200000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (lis 4 #x0020) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x4C 14)    ; [514Ch] = vi_tfbl1 (00200000h)
          ;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x50 14)    ; [5150h] = pe_sr1 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x54 14)    ; [5154h] = pe_tok1 (0296h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x5C 14)                    ; [515Ch] = pi_pe1 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x58 14)    ; [5158h] = pe_sr1_post (0003h)
          ;; Peek 4 perspective 3D EFB pixels (ori avoids lwz sign-extend for offsets >= 8000h)
          (lis 22 #xC800)
          (lwz 7 #x2008 22) (stw 7 #x70 14)   ; [5170h] = p_c22 @ (2,2)   (FF3060C0h)
          (lis 22 #xC800) (ori 22 22 #xE038)
          (lwz 7 0 22) (stw 7 #x74 14)       ; [5174h] = p_c14 @ (14,14) (FF3060C0h)
          (lis 22 #xC800) (ori 22 22 #x8020)
          (lwz 7 0 22) (stw 7 #x78 14)       ; [5178h] = p_m88 @ (8,8)   (FFE08020h)
          (lis 22 #xC800)
          (lwz 7 #x6018 22) (stw 7 #x7C 14)   ; [517Ch] = p_m66 @ (6,6)   (FFE08020h)
          ;; Read XFB1[0] and re-read XFB0[0] to confirm double-buffering isolation
          (lis 22 #x8020)
          (lwz 7 0 22) (stw 7 #x80 14)       ; [5180h] = xfb1 (60B16064h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x84 14)       ; [5184h] = xfb0_after (9E6A9E94h)
          ;; Compute f1_digest = mt_tl ^ mt_br ^ p_c22 ^ p_m88 ^ xfb1 ^ 0296h
          (lwz 23 #x60 14)
          (lwz 6 #x6C 14) (xor 23 23 6)
          (lwz 6 #x70 14) (xor 23 23 6)
          (lwz 6 #x78 14) (xor 23 23 6)
          (lwz 6 #x80 14) (xor 23 23 6)
          (xori 23 23 #x0296)
          (stw 23 #x88 14)                   ; [5188h] = f1_digest (604DAC1Ah)
          (li 8 #x04) (stwbrx 23 17 8)       ; [6404h] = f1_digest (LE)

          ;; === Round 2: IOS_IOCTL /dev/stm/immediate 6002h (send f0_digest) @ 6040h ===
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0295) (cmpw 7 9) (bne fail)

          ;; === Round 3: IOS_IOCTL /dev/stm/immediate 6002h (send f1_digest) @ 6080h ===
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0295) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches f0_digest ^ f1_digest
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x8C 14)                    ; [518Ch] = ack_combined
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

          ;; Final register & GX Grand Milestone telemetry assertions
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0295) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFFE0) (ori 9 9 #xFFE0) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #x2040) (ori 9 9 #x2040) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFFE0) (ori 9 9 #x2040) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #xFFF0) (ori 9 9 #xB010) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 14) (lis 9 #xFFC5) (ori 9 9 #x9D78) (cmpw 7 9) (bne fail)
          (lwz 7 #x34 14) (lis 9 #xFF70) (ori 9 9 #x6050) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 14) (lis 9 #xFF1C) (ori 9 9 #x2428) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 14) (lis 9 #xFF68) (ori 9 9 #xA985) (cmpw 7 9) (bne fail)
          (lwz 7 #x40 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x44 14) (lis 9 #x9E6A) (ori 9 9 #x9E94) (cmpw 7 9) (bne fail)
          (lwz 7 #x4C 14) (lis 9 #x0020) (cmpw 7 9) (bne fail)
          (lwz 7 #x50 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x54 14) (cmpwi 7 #x0296) (bne fail)
          (lwz 7 #x58 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x5C 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x60 14) (lis 9 #xFFF3) (ori 9 9 #x9151) (cmpw 7 9) (bne fail)
          (lwz 7 #x64 14) (lis 9 #xFF99) (ori 9 9 #x94C9) (cmpw 7 9) (bne fail)
          (lwz 7 #x68 14) (lis 9 #xFFE0) (ori 9 9 #xA040) (cmpw 7 9) (bne fail)
          (lwz 7 #x6C 14) (lis 9 #xFFDF) (ori 9 9 #xBF59) (cmpw 7 9) (bne fail)
          (lwz 7 #x70 14) (lis 9 #xFF30) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (lwz 7 #x74 14) (lis 9 #xFF30) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
          (lwz 7 #x78 14) (lis 9 #xFFE0) (ori 9 9 #x8020) (cmpw 7 9) (bne fail)
          (lwz 7 #x7C 14) (lis 9 #xFFE0) (ori 9 9 #x8020) (cmpw 7 9) (bne fail)
          (lwz 7 #x80 14) (lis 9 #x60B1) (ori 9 9 #x6064) (cmpw 7 9) (bne fail)
          (lwz 7 #x84 14) (lis 9 #x9E6A) (ori 9 9 #x9E94) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0295h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0295)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0295)
          (stw 9 #x10 15)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 131072 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(let* ((clr0 (sys.gc::gc-read32 #x0000511C))
       (tw0  (sys.gc::gc-read32 #x00005120))
       (tw8  (sys.gc::gc-read32 #x00005124))
       (rtl  (sys.gc::gc-read32 #x00005128))
       (rbr  (sys.gc::gc-read32 #x0000512C))
       (lttl (sys.gc::gc-read32 #x00005130))
       (lttr (sys.gc::gc-read32 #x00005134))
       (ltbl (sys.gc::gc-read32 #x00005138))
       (ltbr (sys.gc::gc-read32 #x0000513C))
       (clrf (sys.gc::gc-read32 #x00005140)))
  (format t "gx-f0: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X xfb ~8,'0X~%"
          (sys.gc::gc-read32 #x00005100)
          (sys.gc::gc-read32 #x00005104)
          (sys.gc::gc-read32 #x00005108)
          (sys.gc::gc-read32 #x00005110)
          (sys.gc::gc-read32 #x0000510C)
          (sys.gc::gc-read32 #x00005114)
          (sys.gc::gc-read32 #x00005118)
          (sys.gc::gc-read32 #x00005144))
  (format t "gx-f0-px: rtt-clr ~8,'0X w0 ~8,'0X w8 ~8,'0X rtt ~8,'0X/~8,'0X lt ~8,'0X/~8,'0X/~8,'0X/~8,'0X clr ~8,'0X cleared ~D~%"
          clr0 tw0 tw8 rtl rbr lttl lttr ltbl ltbr clrf
          (if (and (= clr0 #xFF102030) (= clrf #xFF102030)) 1 0)))
(let* ((mttl (sys.gc::gc-read32 #x00005160))
       (mttr (sys.gc::gc-read32 #x00005164))
       (mtbl (sys.gc::gc-read32 #x00005168))
       (mtbr (sys.gc::gc-read32 #x0000516C))
       (c22  (sys.gc::gc-read32 #x00005170))
       (c14  (sys.gc::gc-read32 #x00005174))
       (m88  (sys.gc::gc-read32 #x00005178))
       (m66  (sys.gc::gc-read32 #x0000517C))
       (xfb0 (sys.gc::gc-read32 #x00005144))
       (xfb1 (sys.gc::gc-read32 #x00005180))
       (x0af (sys.gc::gc-read32 #x00005184)))
  (format t "gx-f1: tfbl ~8,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X xfb ~8,'0X xfb0-after ~8,'0X diff ~D~%"
          (sys.gc::gc-read32 #x0000514C)
          (sys.gc::gc-read32 #x00005150)
          (sys.gc::gc-read32 #x00005158)
          (sys.gc::gc-read32 #x00005154)
          (sys.gc::gc-read32 #x0000515C)
          xfb1 x0af (if (/= xfb1 xfb0) 1 0))
  (format t "gx-f1-px: mt ~8,'0X/~8,'0X/~8,'0X/~8,'0X persp ~8,'0X/~8,'0X/~8,'0X/~8,'0X zsort ~D~%"
          mttl mttr mtbl mtbr c22 c14 m88 m66
          (if (and (= c22 c14) (= m88 m66) (/= c22 m88)) 1 0)))
(format t "stm-sync: f0 ~8,'0X f1 ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x0000518C)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x0000518C)) 1 0))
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
