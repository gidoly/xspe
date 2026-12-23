;;;; wii_lle_live_gx_complete_grand_milestone_batch300.lisp - Wii LLE Batch 300 (Grand Milestone):
;;;; Unified Broadway GX Complete Suite (I4/I8/IA4 + TEV Swap Table Swizzle +
;;;; LINES/LINE_STRIP/POINTS + Bilinear & Mirror-Wrap + TEV Subtract/Bias/Scale +
;;;; Depth-Only Z-Prepass/ZMODE EQUAL + EFB->TEX RGB565 RTT + Double-Buffer XFB0/XFB1)
;;;; + Starlet Mini-IOS /dev/stm/immediate IPC:
;;;;   - Starlet Boot & Mini-IOS (marker B0070300h, ACK 5A5A0300h):
;;;;       * Releases Broadway via HW_RESETS before unlocking HW_AHBPROT (0 -> FFFFFFFFh).
;;;;       * Services 4 IPC rounds on /dev/stm/immediate (fd=8):
;;;;         OPEN -> IOCTL(f0_digest) -> IOCTL(f1_digest) -> CLOSE.
;;;;   - Frame 0 (I4/I8/IA4 + Swap Table 1 + LINES/LINE_STRIP/POINTS + EFB->XFB0 Copy-Clear):
;;;;       * Pass 0.1: I4 (FFAAAAAAh), I8 (FF5C5C5Ch), IA4 alpha-blended over bg FF2040C0h
;;;;                   (FF7C8AC6h), RGB565 w/ TEV swap table 1 (FF21E7A6h).
;;;;       * Pass 0.2: PE_ZMODE=ALWAYS for bg FF102030h, then LEQUAL+ZUPDATE for
;;;;                   LINES #xA8 (FFFF2030h @ 4,4), LINE_STRIP #xB0 (FF20EE40h @ 12,4/12,12),
;;;;                   POINTS #xB8 (FFFFE020h @ 4,12), SU_LPSIZE BP #x22=00180Ch.
;;;;       * EFB (8x8 @ 2,4) -> XFB0 (00100000h) WITH copy-clear (BP #x52=004803h, clr=FF102030h):
;;;;         XFB0[0]=297767ACh, post-clear EFB (4,4)=FF102030h (cleared=1).
;;;;       * PE_TOKEN=0300h & PE_FINISH, PI_INTSR PE bits 0600h, W1C PE_SR 000Fh->0003h, CP_SR 000Ch.
;;;;       * Sync f0_digest = i4 ^ swap ^ p_tl ^ p_br ^ xfb0 ^ 0300h = 2923E7D0h to Starlet.
;;;;   - Frame 1 (Bilinear + Mirror-Wrap + TEV Subtract/Bias/Scale + Depth-Only Z-Prepass/
;;;;              ZMODE EQUAL + EFB->TEX RGB565 RTT + EFB->XFB1 + VI_TFBL Swap):
;;;;       * Pass 1.1: PE_ZMODE=ALWAYS, 4x4 RGBA8 @ PA 00121000h -> bilinear (FF9C70D4h),
;;;;                   mirror-wrap (FF14F028h), TEV sub K0-TEXC (FF3C4600h),
;;;;                   TEV scale*2+bias-0.5 (FF7C40B8h).
;;;;       * Pass 1.2: Bg (z=100, ZMODE=ALWAYS), depth-only Z-prepass (CMODE0=0, z=50,
;;;;                   ZMODE=LEQUAL+ZUPDATE -> (4,4)=FF102030h), ZMODE EQUAL (000005h,
;;;;                   CMODE0=000018h, z=50 -> (4,4)=FF20E060h, (12,12)=FF102030h),
;;;;                   EFB->TEX RGB565 copy (BP #x52=000043h -> PA 00124000h, word=270C270Ch),
;;;;                   re-sample onto BR [8..16)x[8..16) (ZMODE=ALWAYS -> (12,12)=FF21E363h).
;;;;       * EFB (8x8 @ 2,2) -> XFB1 (00200000h, no clear): XFB1[0]=93659335h != XFB0[0]=297767ACh.
;;;;       * Swap VI_TFBL = 00200000h, PE_TOKEN=0301h & PE_FINISH, sync f1_digest = 9384A35Bh.
;;;;       * Starlet replies ACK=5A5A0300h + combined XOR = BAA7448Bh; Broadway verifies & closes fd=8.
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

(defun gx-quad-insns (x0 y0 x1 y1 z)
  (append
   '((li 4 #x80) (stb 4 0 18)
     (li 4 4) (sth 4 0 18))
   (gx-vtx-r20-insns x0 y0 z)
   (gx-vtx-r20-insns x1 y0 z)
   (gx-vtx-r20-insns x1 y1 z)
   (gx-vtx-r20-insns x0 y1 z)))

(defun gx-line-insns (x0 y0 x1 y1 z)
  (append
   '((li 4 #xA8) (stb 4 0 18)
     (li 4 2) (sth 4 0 18))
   (gx-vtx-r20-insns x0 y0 z)
   (gx-vtx-r20-insns x1 y1 z)))

(defun gx-line-strip-insns (verts z)
  (append
   `((li 4 #xB0) (stb 4 0 18)
     (li 4 ,(length verts)) (sth 4 0 18))
   (apply #'append (mapcar (lambda (p) (gx-vtx-r20-insns (first p) (second p) z)) verts))))

(defun gx-point-insns (x y z)
  (append
   '((li 4 #xB8) (stb 4 0 18)
     (li 4 1) (sth 4 0 18))
   (gx-vtx-r20-insns x y z)))

(defun gx-vtx-uv-r20-insns (x y z s tt)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)
    (li 4 ,s) (sth 4 0 18)
    (li 4 ,tt) (sth 4 0 18)))

(defun gx-quad-uv-st-insns (x0 y0 x1 y1 z s0 t0 s1 t1)
  (append
   '((li 4 #x80) (stb 4 0 18)
     (li 4 4) (sth 4 0 18))
   (gx-vtx-uv-r20-insns x0 y0 z s0 t0)
   (gx-vtx-uv-r20-insns x1 y0 z s1 t0)
   (gx-vtx-uv-r20-insns x1 y1 z s1 t1)
   (gx-vtx-uv-r20-insns x0 y1 z s0 t1)))

(defun gx-quad-uv-insns (x0 y0 x1 y1 z)
  (gx-quad-uv-st-insns x0 y0 x1 y1 z 0 0 1 1))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0300h pass / DEAD0300h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070300h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: f0_digest    (2923E7D0h)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: f1_digest    (9384A35Bh)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (BAA7448Bh)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0300h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl0     (00100000h)   +4Ch: f0_digest    (2923E7D0h)
;;;     +04h: vi_dcr       (0005h)       +50h: vi_tfbl1     (00200000h)
;;;     +08h: pe_sr0       (000Fh)       +54h: pe_sr1       (000Fh)
;;;     +0Ch: pe_tok0      (0300h)       +58h: pe_tok1      (0301h)
;;;     +10h: pe_sr0_post  (0003h)       +5Ch: pe_sr1_post  (0003h)
;;;     +14h: pi_pe0       (0600h)       +60h: pi_pe1       (0600h)
;;;     +18h: cp_sr        (000Ch)       +64h: bilin_px     (FF9C70D4h)
;;;     +1Ch: i4_px        (FFAAAAAAh)   +68h: mirror_px    (FF14F028h)
;;;     +20h: i8_px        (FF5C5C5Ch)   +6Ch: sub_px       (FF3C4600h)
;;;     +24h: ia4_px       (FF7C8AC6h)   +70h: scale_px     (FF7C40B8h)
;;;     +28h: swap_px      (FF21E7A6h)   +74h: zpre_px      (FF102030h)
;;;     +2Ch: p_tl         (FFFF2030h)   +78h: zeq_tl       (FF20E060h)
;;;     +30h: p_tr         (FF20EE40h)   +7Ch: zeq_bg       (FF102030h)
;;;     +34h: p_bl         (FFFFE020h)   +80h: tex565_w0    (270C270Ch)
;;;     +38h: p_br         (FF20EE40h)   +84h: rtt_br       (FF21E363h)
;;;     +3Ch: p_bg         (FF102030h)   +88h: xfb1         (93659335h)
;;;     +40h: p_off        (FF102030h)   +8Ch: xfb0_after   (297767ACh)
;;;     +44h: clr_px_f0    (FF102030h)   +90h: f1_digest    (9384A35Bh)
;;;     +48h: xfb0         (297767ACh)   +94h: ack_combined (BAA7448Bh)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: f0_digest, f1_digest)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0300h, f0_digest ^ f1_digest)
;;;   00100000h: XFB0 (Frame 0 display copy target)
;;;   00120000h: Pass 0.1 Q1 I4  8x8 tile (32 bytes, A6h)
;;;   00120100h: Pass 0.1 Q2 I8  8x4 tile (32 bytes, 5Ch)
;;;   00120200h: Pass 0.1 Q3 IA4 8x4 tile (32 bytes, 8Ch)
;;;   00120300h: Pass 0.1 Q4 RGB565 4x4 tile (32 bytes, E524h)
;;;   00121000h: Pass 1.1 4x4 RGBA8 tiled texture (64 bytes)
;;;   00124000h: Pass 1.2 EFB->TEX RGB565 RTT 4x4 target & texture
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
(dotimes (i 48)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00200000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00121000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00124000 (ash i 2)) 0))
(dotimes (i 256)
  (sys.gc::gc-write32 (+ #x00120000 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; fill EFB [0..15]x[0..15] with bg FF2040C0h
;; (required for Pass 0.1 Q3 IA4 alpha blend) and depth FFFFFFh.
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #xFF2040C0)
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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0300))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070300h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070300))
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
;;      r21=f0_digest(2923E7D0h), r23=f1_digest(9384A35Bh).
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

          ;; === Write 4 GX texture tiles into MEM1 @ 00120000h..0012031Fh (Pass 0.1) ===
          (lis 22 #x8012)
          ;; Q1 I4  8x8 tile @ 00120000h: 32 bytes of A6h
          (lis 4 #xA6A6) (ori 4 4 #xA6A6)
          (stw 4 #x00 22) (stw 4 #x04 22) (stw 4 #x08 22) (stw 4 #x0C 22)
          (stw 4 #x10 22) (stw 4 #x14 22) (stw 4 #x18 22) (stw 4 #x1C 22)
          ;; Q2 I8  8x4 tile @ 00120100h: 32 bytes of 5Ch
          (lis 4 #x5C5C) (ori 4 4 #x5C5C)
          (stw 4 #x100 22) (stw 4 #x104 22) (stw 4 #x108 22) (stw 4 #x10C 22)
          (stw 4 #x110 22) (stw 4 #x114 22) (stw 4 #x118 22) (stw 4 #x11C 22)
          ;; Q3 IA4 8x4 tile @ 00120200h: 32 bytes of 8Ch (A=88h, I=CCh)
          (lis 4 #x8C8C) (ori 4 4 #x8C8C)
          (stw 4 #x200 22) (stw 4 #x204 22) (stw 4 #x208 22) (stw 4 #x20C 22)
          (stw 4 #x210 22) (stw 4 #x214 22) (stw 4 #x218 22) (stw 4 #x21C 22)
          ;; Q4 RGB565 4x4 tile @ 00120300h: 16 texels of E524h (raw E7A621FFh)
          (lis 4 #xE524) (ori 4 4 #xE524)
          (stw 4 #x300 22) (stw 4 #x304 22) (stw 4 #x308 22) (stw 4 #x30C 22)
          (stw 4 #x310 22) (stw 4 #x314 22) (stw 4 #x318 22) (stw 4 #x31C 22)

          ;; === Configure VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl0
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = vi_dcr
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)      ; PE_SR enable token & finish IRQs
          ;; Vertex color (unused by TEV TEXC output, kept white)
          (lis 20 #xFFFF) (ori 20 20 #xFFFF))

        ;; =====================================================================
        ;; FRAME 0: Pass 0.1 (I4/I8/IA4 + Swap Table 1)
        ;;        + Pass 0.2 (LINES / LINE_STRIP / POINTS)
        ;;        + EFB->XFB0 Copy-Clear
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
        ;; Swap table 0 = identity (RGBA), Swap table 1 = (B, R, G, A)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xF8 #x000002)
        (gx-bp-insns #xF9 #x00000D)
        ;; TREF0: enable=1, texcoord=0, texmap=0, chan=0; TEV0 outputs TEXC / TEXA with tswap=0
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; TX_SETMODE0: clamp S/T, nearest mag
        (gx-bp-insns #x80 #x000000)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; --- Pass 0.1: I4 + I8 + IA4 + Swap Table 1 ---
        ;; Q1 TL [0..8)x[0..8): I4 (fmt=0) 8x8 @ 00120000h
        (gx-bp-insns #x88 #x001C07)
        (gx-bp-insns #x94 #x009000)
        (gx-bp-insns #x30 #x000007)
        (gx-bp-insns #x31 #x000007)
        (gx-quad-uv-insns 0 0 8 8 80)

        ;; Q2 TR [8..16)x[0..8): I8 (fmt=1) 8x4 @ 00120100h
        (gx-bp-insns #x88 #x100C07)
        (gx-bp-insns #x94 #x009008)
        (gx-bp-insns #x30 #x000007)
        (gx-bp-insns #x31 #x000003)
        (gx-quad-uv-insns 8 0 16 8 80)

        ;; Q3 BL [0..8)x[8..16): IA4 (fmt=2) 8x4 @ 00120200h, alpha blended over bg FF2040C0h
        (gx-bp-insns #x41 #x0004B9)
        (gx-bp-insns #x88 #x200C07)
        (gx-bp-insns #x94 #x009010)
        (gx-bp-insns #x30 #x000007)
        (gx-bp-insns #x31 #x000003)
        (gx-quad-uv-insns 0 8 8 16 80)

        ;; Q4 BR [8..16)x[8..16): RGB565 (fmt=4) 4x4 @ 00120300h, TEV swap table 1 (tswap=1)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xC1 #x08FFC4)
        (gx-bp-insns #x88 #x400C03)
        (gx-bp-insns #x94 #x009018)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        (gx-quad-uv-insns 8 8 16 16 80)

        ;; Save all 4 Pass 0.1 EFB quadrant pixels (ori avoids lwz sign-extend for offsets >= 8000h)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x1C 14)   ; [511Ch] = i4_px   @ (4,4)   (FFAAAAAAh)
          (lwz 7 #x4030 22) (stw 7 #x20 14)   ; [5120h] = i8_px   @ (12,4)  (FF5C5C5Ch)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x24 14)       ; [5124h] = ia4_px  @ (4,12)  (FF7C8AC6h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x28 14))      ; [5128h] = swap_px @ (12,12) (FF21E7A6h)

        ;; --- Pass 0.2: LINES / LINE_STRIP / POINTS + SU_LPSIZE (BP #x22 = 00180Ch) ---
        (gx-xf-insns #x103F 0)
        (gx-bp-insns #x22 #x00180C)
        (gx-bp-insns #x00 #x000010)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; Background quad [0..16]x[0..16] @ z=100, RGBA 102030FFh (PE_ZMODE = ALWAYS + ZUPDATE)
        (gx-bp-insns #x40 #x00001F)
        '((lis 20 #x1020) (ori 20 20 #x30FF))
        (gx-quad-insns 0 0 16 16 100)

        ;; Switch to LEQUAL + ZUPDATE (000017h) for LINES / LINE_STRIP / POINTS @ z=80
        (gx-bp-insns #x40 #x000017)
        ;; LINES (#xA8): red segment (3,4)->(7,4) @ z=80, RGBA FF2030FFh
        '((lis 20 #xFF20) (ori 20 20 #x30FF))
        (gx-line-insns 3 4 7 4 80)
        ;; LINE_STRIP (#xB0): green 3-vertex polyline (9,4)->(12,4)->(12,14) @ z=80
        '((lis 20 #x20EE) (ori 20 20 #x40FF))
        (gx-line-strip-insns '((9 4) (12 4) (12 14)) 80)
        ;; POINTS (#xB8): yellow point @ (4,12), z=80, RGBA FFE020FFh
        '((lis 20 #xFFE0) (ori 20 20 #x20FF))
        (gx-point-insns 4 12 80)

        ;; Save all 4 primitive EFB pixels + 2 background pixels BEFORE copy-clear
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x2C 14)   ; [512Ch] = p_tl  @ (4,4)   (FFFF2030h)
          (lwz 7 #x4030 22) (stw 7 #x30 14)   ; [5130h] = p_tr  @ (12,4)  (FF20EE40h)
          (lwz 7 #x2008 22) (stw 7 #x3C 14)   ; [513Ch] = p_bg  @ (2,2)   (FF102030h)
          (lwz 7 #x2010 22) (stw 7 #x40 14)   ; [5140h] = p_off @ (4,2)   (FF102030h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x34 14)       ; [5134h] = p_bl  @ (4,12)  (FFFFE020h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x38 14))      ; [5138h] = p_br  @ (12,12) (FF20EE40h)

        ;; Copy EFB (8x8 @ 2,4) -> XFB0 (00100000h) WITH copy-clear (BP #x52 = 004803h, clr=FF102030h)
        (gx-bp-insns #x49 #x001002)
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
        ;; Emit PE_TOKEN=0300h & PE_FINISH
        (gx-bp-insns #x48 #x000300)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr0 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok0 (0300h)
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
          (lwz 7 #x4010 22) (stw 7 #x44 14)   ; [5144h] = clr_px_f0 (FF102030h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x48 14)       ; [5148h] = xfb0 (297767ACh)
          ;; Compute f0_digest = i4_px ^ swap_px ^ p_tl ^ p_br ^ xfb0 ^ 0300h
          (lwz 21 #x1C 14)
          (lwz 6 #x28 14) (xor 21 21 6)
          (lwz 6 #x2C 14) (xor 21 21 6)
          (lwz 6 #x38 14) (xor 21 21 6)
          (lwz 6 #x48 14) (xor 21 21 6)
          (xori 21 21 #x0300)
          (stw 21 #x4C 14)                   ; [514Ch] = f0_digest (2923E7D0h)
          (li 8 #x00) (stwbrx 21 17 8)       ; [6400h] = f0_digest (LE)

          ;; =====================================================================
          ;; FRAME 1: Pass 1.1 (Bilinear + Mirror-Wrap + TEV Sub + Bias/Scale)
          ;;        + Pass 1.2 (Depth-Only Z-Prepass + ZMODE EQUAL + RGB565 RTT)
          ;;        + EFB->XFB1 + VI_TFBL Swap
          ;; =====================================================================
          ;; === Write 4x4 RGBA8 tiled texture into MEM1 @ 00121000h..0012103Fh ===
          (lis 22 #x8012) (ori 22 22 #x1000)
          ;; AR plane (32 bytes)
          (lis 4 #xFFF0) (ori 4 4 #xFF14) (stw 4 #x00 22)
          (lis 4 #xFF28) (ori 4 4 #xFFF0) (stw 4 #x04 22)
          (lis 4 #xFFF0) (ori 4 4 #xFF14) (stw 4 #x08 22)
          (lis 4 #xFF28) (ori 4 4 #xFFF0) (stw 4 #x0C 22)
          (lis 4 #xFF14) (ori 4 4 #xFFDC) (stw 4 #x10 22)
          (lis 4 #xFFBE) (ori 4 4 #xFF28) (stw 4 #x14 22)
          (lis 4 #xFF14) (ori 4 4 #xFFDC) (stw 4 #x18 22)
          (lis 4 #xFFBE) (ori 4 4 #xFF28) (stw 4 #x1C 22)
          ;; GB plane (32 bytes)
          (lis 4 #x1428) (ori 4 4 #xF028) (stw 4 #x20 22)
          (lis 4 #x14F0) (ori 4 4 #xDC14) (stw 4 #x24 22)
          (lis 4 #x1428) (ori 4 4 #xF028) (stw 4 #x28 22)
          (lis 4 #x14F0) (ori 4 4 #xDC14) (stw 4 #x2C 22)
          (lis 4 #xDCDC) (ori 4 4 #x14DC) (stw 4 #x30 22)
          (lis 4 #xA0DC) (ori 4 4 #x78F0) (stw 4 #x34 22)
          (lis 4 #xDCDC) (ori 4 4 #x14DC) (stw 4 #x38 22)
          (lis 4 #xA0DC) (ori 4 4 #x78F0) (stw 4 #x3C 22)
          ;; Vertex color (unused by TEV TEXC output, kept white)
          (lis 20 #xFFFF) (ori 20 20 #xFFFF))

        ;; --- Pass 1.1: Bilinear + Mirror-Wrap + TEV Sub + Bias/Scale ---
        (gx-xf-insns #x103F 1)
        (gx-xf-insns #x1040 #x00000280)
        (gx-bp-insns #x00 #x000011)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x41 #x000018)
        ;; Swap table 0 = identity (RGBA), KSEL0: kcsel=12 (K0)
        (gx-bp-insns #xF6 #x0000C4)
        (gx-bp-insns #xF7 #x00000E)
        ;; K0 = RGBA FAE6C8FFh
        (gx-bp-insns #xE0 #x8FF0FA)
        (gx-bp-insns #xE1 #x8E60C8)
        ;; TREF0: enable=1, texcoord=0, texmap=0, chan=0; TEV0 outputs TEXC / TEXA with tswap=0
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; Bind shared 4x4 RGBA8 (fmt=6) texture @ 00121000h (00121000h >> 5 = 009080h)
        (gx-bp-insns #x88 #x600C03)
        (gx-bp-insns #x94 #x009080)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; Q1 TL [0..8)x[0..8): Bilinear (mag=1, min=4, clamp), UV [0..1]x[0..1]
        (gx-bp-insns #x80 #x000090)
        (gx-quad-uv-insns 0 0 8 8 80)

        ;; Q2 TR [8..16)x[0..8): Mirror-Wrap (wrap_s=2, wrap_t=2, nearest), UV [1..2]x[1..2]
        (gx-bp-insns #x80 #x00000A)
        (gx-quad-uv-st-insns 8 0 16 8 80 1 1 2 2)

        ;; Q3 BL [0..8)x[8..16): TEV Subtract (op=1, clamp=1: K0 - TEXC), nearest clamp
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #xC0 #x0C8FFE)
        (gx-quad-uv-insns 0 8 8 16 80)

        ;; Q4 BR [8..16)x[8..16): TEV Scale *2 + Bias -0.5 ((TEXC - 128) * 2), nearest clamp
        (gx-bp-insns #xC0 #x1AFFF8)
        (gx-quad-uv-insns 8 8 16 16 80)

        ;; Save all 4 Pass 1.1 EFB quadrant pixels
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x64 14)   ; [5164h] = bilin_px  @ (4,4)   (FF9C70D4h)
          (lwz 7 #x4030 22) (stw 7 #x68 14)   ; [5168h] = mirror_px @ (12,4)  (FF14F028h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x6C 14)       ; [516Ch] = sub_px    @ (4,12)  (FF3C4600h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x70 14))      ; [5170h] = scale_px  @ (12,12) (FF7C40B8h)

        ;; --- Pass 1.2: Depth-Only Z-Prepass + ZMODE EQUAL + EFB->TEX RGB565 RTT ---
        ;; Restore swap table 0 identity & TEV0 = RASC/RASA
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)

        ;; Background: solid dark 102030FFh covering [0..16]x[0..16] at z=100 (ZMODE = ALWAYS)
        (gx-bp-insns #x40 #x00001F)
        '((lis 20 #x1020) (ori 20 20 #x30FF))
        (gx-quad-uv-insns 0 0 16 16 100)

        ;; Depth-Only Z-Prepass: CMODE0=000000h, ZMODE = LEQUAL + ZUPDATE (000017h), [0..8)x[0..8) @ z=50
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000000)
        '((lis 20 #xF020) (ori 20 20 #x20FF))
        (gx-quad-uv-insns 0 0 8 8 50)
        ;; Peek EFB (4,4): color write masked off, must still be FF102030h
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x74 14))  ; [5174h] = zpre_px (FF102030h)

        ;; ZMODE EQUAL Shading: BP #x40 = 000005h (z_en=1, func=2 EQUAL, z_update=0), CMODE0=000018h
        (gx-bp-insns #x40 #x000005)
        (gx-bp-insns #x41 #x000018)
        '((lis 20 #x20E0) (ori 20 20 #x60FF))
        (gx-quad-uv-insns 0 0 16 16 50)
        ;; Peek EFB (4,4) -> zeq_tl (FF20E060h) and (12,12) -> zeq_bg (FF102030h)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x78 14)   ; [5178h] = zeq_tl @ (4,4)   (FF20E060h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x7C 14))      ; [517Ch] = zeq_bg @ (12,12) (FF102030h)

        ;; EFB->TEX RGB565 Copy [0..4)x[0..4) -> MEM1 PA 00124000h (00124000h >> 5 = 009200h, fmt=4)
        (gx-bp-insns #x49 #x000000)
        (gx-bp-insns #x4A #x000C03)
        (gx-bp-insns #x4B #x009200)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x000043)
        ;; Read copied RGB565 tile word @ MEM1 PA 00124000h
        '((lis 22 #x8012) (ori 22 22 #x4000)
          (lwz 7 0 22) (stw 7 #x80 14))      ; [5180h] = tex565_w0 (270C270Ch)
        ;; Bind PA 00124000h as RGB565 (fmt=4) 4x4 TEXMAP0, TEV0 = TEXC/TEXA, ZMODE = ALWAYS (00001Fh)
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x400C03)
        (gx-bp-insns #x94 #x009200)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        (gx-bp-insns #x40 #x00001F)
        '((lis 20 #xFFFF) (ori 20 20 #xFFFF))
        (gx-quad-uv-insns 8 8 16 16 50)

        ;; Copy EFB (8x8 @ 2,2) -> XFB1 (00200000h) without clear (BP #x52 = 004003h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x010000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0301h & PE_FINISH
        (gx-bp-insns #x48 #x000301)
        (gx-bp-insns #x45 #x000002)
        '(;; Swap VI_TFBL = XFB1 (00200000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (lis 4 #x0020) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x50 14)    ; [5150h] = vi_tfbl1 (00200000h)
          ;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x54 14)    ; [5154h] = pe_sr1 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x58 14)    ; [5158h] = pe_tok1 (0301h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x60 14)                    ; [5160h] = pi_pe1 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x5C 14)    ; [515Ch] = pe_sr1_post (0003h)
          ;; Peek BR (12,12) after RGB565 RTT re-sample (ori avoids lwz sign-extend for offsets >= 8000h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x84 14)       ; [5184h] = rtt_br @ (12,12) (FF21E363h)
          ;; Read XFB1[0] and re-read XFB0[0] to confirm double-buffering isolation
          (lis 22 #x8020)
          (lwz 7 0 22) (stw 7 #x88 14)       ; [5188h] = xfb1 (93659335h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x8C 14)       ; [518Ch] = xfb0_after (297767ACh)
          ;; Compute f1_digest = bilin_px ^ scale_px ^ zeq_tl ^ rtt_br ^ xfb1 ^ 0301h
          (lwz 23 #x64 14)
          (lwz 6 #x70 14) (xor 23 23 6)
          (lwz 6 #x78 14) (xor 23 23 6)
          (lwz 6 #x84 14) (xor 23 23 6)
          (lwz 6 #x88 14) (xor 23 23 6)
          (xori 23 23 #x0301)
          (stw 23 #x90 14)                   ; [5190h] = f1_digest (9384A35Bh)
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0300) (cmpw 7 9) (bne fail)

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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0300) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches f0_digest ^ f1_digest
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x94 14)                    ; [5194h] = ack_combined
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
          (lwz 7 #x0C 14) (cmpwi 7 #x0300) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFFAA) (ori 9 9 #xAAAA) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFF5C) (ori 9 9 #x5C5C) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #xFF7C) (ori 9 9 #x8AC6) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFF21) (ori 9 9 #xE7A6) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #xFFFF) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 14) (lis 9 #xFF20) (ori 9 9 #xEE40) (cmpw 7 9) (bne fail)
          (lwz 7 #x34 14) (lis 9 #xFFFF) (ori 9 9 #xE020) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 14) (lis 9 #xFF20) (ori 9 9 #xEE40) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x40 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x44 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x48 14) (lis 9 #x2977) (ori 9 9 #x67AC) (cmpw 7 9) (bne fail)
          (lwz 7 #x50 14) (lis 9 #x0020) (cmpw 7 9) (bne fail)
          (lwz 7 #x54 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x58 14) (cmpwi 7 #x0301) (bne fail)
          (lwz 7 #x5C 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x60 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x64 14) (lis 9 #xFF9C) (ori 9 9 #x70D4) (cmpw 7 9) (bne fail)
          (lwz 7 #x68 14) (lis 9 #xFF14) (ori 9 9 #xF028) (cmpw 7 9) (bne fail)
          (lwz 7 #x6C 14) (lis 9 #xFF3C) (ori 9 9 #x4600) (cmpw 7 9) (bne fail)
          (lwz 7 #x70 14) (lis 9 #xFF7C) (ori 9 9 #x40B8) (cmpw 7 9) (bne fail)
          (lwz 7 #x74 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x78 14) (lis 9 #xFF20) (ori 9 9 #xE060) (cmpw 7 9) (bne fail)
          (lwz 7 #x7C 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x80 14) (lis 9 #x270C) (ori 9 9 #x270C) (cmpw 7 9) (bne fail)
          (lwz 7 #x84 14) (lis 9 #xFF21) (ori 9 9 #xE363) (cmpw 7 9) (bne fail)
          (lwz 7 #x88 14) (lis 9 #x9365) (ori 9 9 #x9335) (cmpw 7 9) (bne fail)
          (lwz 7 #x8C 14) (lis 9 #x2977) (ori 9 9 #x67AC) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0300h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0300)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0300)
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
(let* ((i4px  (sys.gc::gc-read32 #x0000511C))
       (i8px  (sys.gc::gc-read32 #x00005120))
       (ia4px (sys.gc::gc-read32 #x00005124))
       (swpx  (sys.gc::gc-read32 #x00005128))
       (ptl   (sys.gc::gc-read32 #x0000512C))
       (ptr   (sys.gc::gc-read32 #x00005130))
       (pbl   (sys.gc::gc-read32 #x00005134))
       (pbr   (sys.gc::gc-read32 #x00005138))
       (pbg   (sys.gc::gc-read32 #x0000513C))
       (poff  (sys.gc::gc-read32 #x00005140))
       (clrf  (sys.gc::gc-read32 #x00005144)))
  (format t "gx-f0: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X xfb ~8,'0X~%"
          (sys.gc::gc-read32 #x00005100)
          (sys.gc::gc-read32 #x00005104)
          (sys.gc::gc-read32 #x00005108)
          (sys.gc::gc-read32 #x00005110)
          (sys.gc::gc-read32 #x0000510C)
          (sys.gc::gc-read32 #x00005114)
          (sys.gc::gc-read32 #x00005118)
          (sys.gc::gc-read32 #x00005148))
  (format t "gx-f0-px: tex ~8,'0X/~8,'0X/~8,'0X/~8,'0X prim ~8,'0X/~8,'0X/~8,'0X/~8,'0X bg ~8,'0X/~8,'0X clr ~8,'0X cleared ~D~%"
          i4px i8px ia4px swpx ptl ptr pbl pbr pbg poff clrf
          (if (and (= clrf #xFF102030) (= ptr pbr) (= pbg poff) (/= pbg ptl)) 1 0)))
(let* ((bilin  (sys.gc::gc-read32 #x00005164))
       (mirror (sys.gc::gc-read32 #x00005168))
       (subpx  (sys.gc::gc-read32 #x0000516C))
       (scale  (sys.gc::gc-read32 #x00005170))
       (zpre   (sys.gc::gc-read32 #x00005174))
       (zeqtl  (sys.gc::gc-read32 #x00005178))
       (zeqbg  (sys.gc::gc-read32 #x0000517C))
       (t565   (sys.gc::gc-read32 #x00005180))
       (rttbr  (sys.gc::gc-read32 #x00005184))
       (xfb0   (sys.gc::gc-read32 #x00005148))
       (xfb1   (sys.gc::gc-read32 #x00005188))
       (x0af   (sys.gc::gc-read32 #x0000518C)))
  (format t "gx-f1: tfbl ~8,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X xfb ~8,'0X xfb0-after ~8,'0X diff ~D~%"
          (sys.gc::gc-read32 #x00005150)
          (sys.gc::gc-read32 #x00005154)
          (sys.gc::gc-read32 #x0000515C)
          (sys.gc::gc-read32 #x00005158)
          (sys.gc::gc-read32 #x00005160)
          xfb1 x0af (if (/= xfb1 xfb0) 1 0))
  (format t "gx-f1-px: ops ~8,'0X/~8,'0X/~8,'0X/~8,'0X zpre ~8,'0X zeq ~8,'0X/~8,'0X tex565 ~8,'0X rtt ~8,'0X ok ~D~%"
          bilin mirror subpx scale zpre zeqtl zeqbg t565 rttbr
          (if (and (= zpre #xFF102030) (= zeqtl #xFF20E060) (= zeqbg #xFF102030)
                   (= t565 #x270C270C) (= rttbr #xFF21E363)) 1 0)))
(format t "stm-sync: f0 ~8,'0X f1 ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x00005194)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x00005194)) 1 0))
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
