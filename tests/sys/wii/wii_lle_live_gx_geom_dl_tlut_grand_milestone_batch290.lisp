;;;; wii_lle_live_gx_geom_dl_tlut_grand_milestone_batch290.lisp - Wii LLE Batch 290 (Grand Milestone):
;;;; Unified Broadway GX Geometry, Display List & TLUT Palette Suite + Starlet Mini-IOS /dev/stm/immediate IPC:
;;;;   - Starlet Boot & Mini-IOS (marker B0070290h, ACK 5A5A0290h):
;;;;       * Releases Broadway via HW_RESETS before unlocking HW_AHBPROT (0 -> FFFFFFFFh).
;;;;       * Services 4 IPC rounds on /dev/stm/immediate (fd=8):
;;;;         OPEN -> IOCTL(f0_digest) -> IOCTL(f1_digest) -> CLOSE.
;;;;   - Frame 0 (CALL_DL + INDEX8 TRIANGLE_STRIP/TRIANGLES + INDEX16 TRIANGLE_FAN +
;;;;              Backface Culling cull=1 + XF Matrix Translate +8,+8 + EFB->XFB0 Copy-Clear):
;;;;       * Pass 0.1: CALL_DL (#x40) @ PA 00120200h (INDEX8 TRIANGLE_STRIP + TRIANGLES)
;;;;                   -> dl-tl=FF2080E0h, dl-br=FFE04020h.
;;;;       * Pass 0.2: INDEX16 TRIANGLE_FAN bg (z=80), cull=1 (BP #x00=004010h) culls CCW red tri
;;;;                   and accepts CW green tri, XF Matrix 0 translate (tx=+8.0f, ty=+8.0f) draws
;;;;                   local [0..8]x[0..8] orange TRIANGLE_FAN updating (12,12)
;;;;                   -> tl=FF2080E0h, tr=FF20E040h, bl=FF2080E0h, br=FFE0A020h.
;;;;       * EFB (8x8 @ 2,2) -> XFB0 (00100000h) WITH copy-clear (BP #x52=004803h, clr=FF102030h):
;;;;         XFB0[0]=6FB86F4Fh, post-clear EFB (4,4)=FF102030h (cleared=1).
;;;;       * PE_TOKEN=0290h & PE_FINISH, PI_INTSR PE bits 0600h, W1C PE_SR 000Fh->0003h, CP_SR 000Ch.
;;;;       * Sync f0_digest = dl_tl ^ dl_br ^ fan_tr ^ fan_br ^ xfb0 ^ 0290h = 6FB8ED7Fh to Starlet.
;;;;   - Frame 1 (CI8 RGB565 TLUT + IA8 + CI4 RGB5A3 TLUT Alpha Blend + EFB->XFB1 + VI_TFBL Swap):
;;;;       * Resets XF Matrix 0 to identity (tx=0, ty=0), cull=0 (BP #x00=000011h),
;;;;         direct vertex format (VCD_LO=00002200h, VCD_HI=00000001h).
;;;;       * Pass 1.1: CI8 8x4 RGB565 TLUT quad (z=120) -> ci8-tl=FFFF1010h, ci8-br=FFFFA600h.
;;;;       * Pass 1.2: Solid bg 2040C0FFh (z=100) + IA8 4x4 alpha-blended quad (z=80) -> ia8-tl=FF8090D0h.
;;;;       * Pass 1.3: CI4 8x8 RGB5A3 TLUT alpha-blended quad (z=60)
;;;;                   -> tl=FFC850A6h, tr=FF00FF42h, bl=FFCE803Ah, br=FF0808FFh.
;;;;       * EFB (8x8 @ 2,2) -> XFB1 (00200000h, no clear): XFB1[0]=8E9E8E75h (odd-col low nibble D
;;;;         @ (2,2)/(3,2) lets IA8 FF8090D0h show through) != XFB0[0]=6FB86F4Fh.
;;;;       * Swap VI_TFBL = 00200000h, PE_TOKEN=0291h & PE_FINISH, sync f1_digest = 71DEF27Dh.
;;;;       * Starlet replies ACK=5A5A0290h + combined XOR = 1E661F02h; Broadway verifies & closes fd=8.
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

(defun gx-call-dl-insns (addr size)
  (let ((ahi (logand (ash addr -16) #xFFFF))
        (alo (logand addr #xFFFF))
        (shi (logand (ash size -16) #xFFFF))
        (slo (logand size #xFFFF)))
    `((li 4 #x40) (stb 4 0 18)
      (lis 4 ,ahi) (ori 4 4 ,alo) (stw 4 0 18)
      (lis 4 ,shi) (ori 4 4 ,slo) (stw 4 0 18))))

(defun gx-draw-hdr-insns (op count)
  `((li 4 ,(logand op #xFF)) (stb 4 0 18)
    (li 4 ,(logand count #xFFFF)) (sth 4 0 18)))

(defun gx-idx16-pc-insns (pos-idx col-idx)
  `((lis 4 ,(logand pos-idx #xFFFF))
    (ori 4 4 ,(logand col-idx #xFFFF))
    (stw 4 0 18)))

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
;;;     +10h: verify       (BE, 600D0290h pass / DEAD0290h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070290h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: f0_digest    (6FB8ED7Fh)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: f1_digest    (71DEF27Dh)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (1E661F02h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0290h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl0     (00100000h)   +44h: pe_sr1       (000Fh)
;;;     +04h: vi_dcr       (0005h)       +48h: pe_tok1      (0291h)
;;;     +08h: pe_sr0       (000Fh)       +4Ch: pe_sr1_post  (0003h)
;;;     +0Ch: pe_tok0      (0290h)       +50h: pi_pe1       (0600h)
;;;     +10h: pe_sr0_post  (0003h)       +54h: ci8_tl       (FFFF1010h)
;;;     +14h: pi_pe0       (0600h)       +58h: ci8_br       (FFFFA600h)
;;;     +18h: cp_sr        (000Ch)       +5Ch: bg_px        (FF2040C0h)
;;;     +1Ch: dl_tl        (FF2080E0h)   +60h: ia8_tl       (FF8090D0h)
;;;     +20h: dl_br        (FFE04020h)   +64h: ci4_tl       (FFC850A6h)
;;;     +24h: fan_tl       (FF2080E0h)   +68h: ci4_tr       (FF00FF42h)
;;;     +28h: fan_tr       (FF20E040h)   +6Ch: ci4_bl       (FFCE803Ah)
;;;     +2Ch: fan_bl       (FF2080E0h)   +70h: ci4_br       (FF0808FFh)
;;;     +30h: fan_br       (FFE0A020h)   +74h: xfb1         (8E9E8E75h)
;;;     +34h: clr_px       (FF102030h)   +78h: xfb0_after   (6FB86F4Fh)
;;;     +38h: xfb0         (6FB86F4Fh)   +7Ch: f1_digest    (71DEF27Dh)
;;;     +3Ch: f0_digest    (6FB8ED7Fh)   +80h: ack_combined (1E661F02h)
;;;     +40h: vi_tfbl1     (00200000h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: f0_digest, f1_digest)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0290h, f0_digest ^ f1_digest)
;;;   00100000h: XFB0 (Frame 0 display copy target)
;;;   00120000h: INDEX8 position array (s16 XYZ, stride 6, 42 bytes)
;;;   00120100h: INDEX8 color0 array (RGBA8, stride 4, 8 bytes)
;;;   00120200h: 32-byte-aligned GX Display List (32 bytes)
;;;   00120400h: INDEX16 position array (s16 XYZ, stride 6, 84 bytes)
;;;   00120500h: INDEX16 color0 array (RGBA8, stride 4, 16 bytes)
;;;   00121000h: 8x4 CI8 tiled texture (32 bytes)
;;;   00121100h: 8x8 CI4 tiled texture (32 bytes)
;;;   00121200h: 4x4 IA8 tiled texture (32 bytes)
;;;   00122000h: RGB565 TLUT palette (128 bytes)
;;;   00123000h: RGB5A3 TLUT palette (32 bytes)
;;;   00200000h: XFB1 (Frame 1 display copy target)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX telemetry (5100h),
;; IPC/digest buffers (6000h..64FFh), XFB0/XFB1 (100000h, 200000h), geometry and tile/TLUT slots.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 36)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00200000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00120000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00120100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00120200 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00120500 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00121000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00121100 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00121200 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00120400 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00122000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00123000 (ash i 2)) 0))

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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0290))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070290h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070290))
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
;;      r21=f0_digest(6FB8ED7Fh), r23=f1_digest(71DEF27Dh).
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

          ;; === Frame 0 Data Setup ===
          ;; INDEX8 position array (s16 XYZ, stride 6) @ MEM1 PA 00120000h
          (lis 22 #x8012)
          (li 4 0)  (sth 4 #x00 22) (li 4 0)  (sth 4 #x02 22) (li 4 80) (sth 4 #x04 22)
          (li 4 16) (sth 4 #x06 22) (li 4 0)  (sth 4 #x08 22) (li 4 80) (sth 4 #x0A 22)
          (li 4 0)  (sth 4 #x0C 22) (li 4 16) (sth 4 #x0E 22) (li 4 80) (sth 4 #x10 22)
          (li 4 16) (sth 4 #x12 22) (li 4 16) (sth 4 #x14 22) (li 4 80) (sth 4 #x16 22)
          (li 4 4)  (sth 4 #x18 22) (li 4 16) (sth 4 #x1A 22) (li 4 40) (sth 4 #x1C 22)
          (li 4 16) (sth 4 #x1E 22) (li 4 4)  (sth 4 #x20 22) (li 4 40) (sth 4 #x22 22)
          (li 4 16) (sth 4 #x24 22) (li 4 16) (sth 4 #x26 22) (li 4 40) (sth 4 #x28 22)
          ;; INDEX8 color0 array (RGBA8, stride 4) @ MEM1 PA 00120100h
          (lis 22 #x8012) (ori 22 22 #x0100)
          (lis 4 #x2080) (ori 4 4 #xE0FF) (stw 4 #x00 22)
          (lis 4 #xE040) (ori 4 4 #x20FF) (stw 4 #x04 22)
          ;; 32-byte-aligned GX Display List @ MEM1 PA 00120200h (32 bytes)
          ;;   98 0004  00 00  01 00  02 00  03 00  (TRIANGLE_STRIP, 4 indexed verts)
          ;;   90 0003  04 01  05 01  06 01         (TRIANGLES,      3 indexed verts)
          ;;   00 x 12                              (NOP pad)
          (lis 22 #x8012) (ori 22 22 #x0200)
          (lis 4 #x9800) (ori 4 4 #x0400) (stw 4 #x00 22)
          (lis 4 #x0001) (ori 4 4 #x0002) (stw 4 #x04 22)
          (lis 4 #x0003) (ori 4 4 #x0090) (stw 4 #x08 22)
          (lis 4 #x0003) (ori 4 4 #x0401) (stw 4 #x0C 22)
          (lis 4 #x0501) (ori 4 4 #x0601) (stw 4 #x10 22)
          (li 4 0) (stw 4 #x14 22) (stw 4 #x18 22) (stw 4 #x1C 22)
          ;; INDEX16 position array (s16 XYZ, stride 6) @ MEM1 PA 00120400h
          (lis 22 #x8012) (ori 22 22 #x0400)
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
          ;; INDEX16 color0 array (RGBA8, stride 4) @ MEM1 PA 00120500h
          (lis 22 #x8012) (ori 22 22 #x0500)
          (lis 4 #x2080) (ori 4 4 #xE0FF) (stw 4 #x00 22)
          (lis 4 #xE020) (ori 4 4 #x20FF) (stw 4 #x04 22)
          (lis 4 #x20E0) (ori 4 4 #x40FF) (stw 4 #x08 22)
          (lis 4 #xE0A0) (ori 4 4 #x20FF) (stw 4 #x0C 22)

          ;; === Frame 0 Setup: VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl0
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
        ;; Shared BP state: scissor [0..15]x[0..15], GENMODE (cull=0, 1 TEV stage),
        ;; ZMODE LEQUAL+ZUPDATE, CMODE0 blend off, ALPHAFUNC ALWAYS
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

        ;; === Frame 0 Pass 0.1: CALL_DL (#x40) INDEX8 TRIANGLE_STRIP + TRIANGLES ===
        (gx-cp-insns #xA0 #x00120000)
        (gx-cp-insns #xB0 #x00000006)
        (gx-cp-insns #xA2 #x00120100)
        (gx-cp-insns #xB2 #x00000004)
        (gx-cp-insns #x50 #x00004400)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00014007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        (gx-call-dl-insns #x00120200 #x00000020)
        '(;; Peek dl_tl @ (4,4) [FF2080E0h] and dl_br @ (12,12) [FFE04020h]
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x1C 14)
          (ori 22 22 #xC030) (lwz 7 0 22) (stw 7 #x20 14))

        ;; === Frame 0 Pass 0.2: INDEX16 TRIANGLE_FAN + Backface Culling + XF Matrix Translate ===
        (gx-cp-insns #xA0 #x00120400)
        (gx-cp-insns #xB0 #x00000006)
        (gx-cp-insns #xA2 #x00120500)
        (gx-cp-insns #xB2 #x00000004)
        (gx-cp-insns #x50 #x00006600)
        (gx-cp-insns #x60 #x00000000)
        ;; Pass 0.2a: TRIANGLE_FAN (#xA0), cull=0, identity mtx 0 -> [0..16]x[0..16] blue bg
        (gx-draw-hdr-insns #xA0 4)
        (gx-idx16-pc-insns 0 0)
        (gx-idx16-pc-insns 1 0)
        (gx-idx16-pc-insns 2 0)
        (gx-idx16-pc-insns 3 0)
        ;; Pass 0.2b: GENMODE cull=1 (back-face cull: area<0 culled)
        (gx-bp-insns #x00 #x004010)
        ;; CCW red triangle over (4,4) -> CULLED
        (gx-draw-hdr-insns #x90 3)
        (gx-idx16-pc-insns 4 1)
        (gx-idx16-pc-insns 5 1)
        (gx-idx16-pc-insns 6 1)
        ;; Pass 0.2c: CW green triangle over (12,4) -> ACCEPTED
        (gx-draw-hdr-insns #x90 3)
        (gx-idx16-pc-insns 7 2)
        (gx-idx16-pc-insns 8 2)
        (gx-idx16-pc-insns 9 2)
        ;; Pass 0.2d: XF Position Matrix 0 translate tx=+8.0f (41000000h), ty=+8.0f (41000000h)
        (gx-xf-insns #x0003 #x41000000)
        (gx-xf-insns #x0007 #x41000000)
        ;; Re-draw local [0..8]x[0..8] CW TRIANGLE_FAN -> translated to [8..16]x[8..16] orange
        (gx-draw-hdr-insns #xA0 4)
        (gx-idx16-pc-insns 10 3)
        (gx-idx16-pc-insns 11 3)
        (gx-idx16-pc-insns 12 3)
        (gx-idx16-pc-insns 13 3)
        '(;; Peek all 4 EFB quadrants (ori avoids lwz sign-extend for offsets >= 8000h)
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x24 14)  ; [5124h] = fan_tl (FF2080E0h)
          (lwz 7 #x4030 22) (stw 7 #x28 14)  ; [5128h] = fan_tr (FF20E040h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x2C 14)       ; [512Ch] = fan_bl (FF2080E0h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x30 14))      ; [5130h] = fan_br (FFE0A020h)

        ;; === Frame 0 Copy-Clear: EFB (8x8 @ 2,2) -> XFB0 (00100000h), BP #x52 = 004803h ===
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
        ;; Emit PE_TOKEN=0290h & PE_FINISH
        (gx-bp-insns #x48 #x000290)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr0 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok0 (0290h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x14 14)                    ; [5114h] = pi_pe0 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 14)    ; [5110h] = pe_sr0_post (0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x18 14)    ; [5118h] = cp_sr (000Ch)
          ;; Peek post-clear EFB (4,4) [FF102030h] and XFB0[0] [6FB86F4Fh]
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x34 14)  ; [5134h] = clr_px
          (lis 22 #x8010)
          (lwz 6 0 22) (stw 6 #x38 14)       ; [5138h] = xfb0
          ;; Compute f0_digest = dl_tl ^ dl_br ^ fan_tr ^ fan_br ^ xfb0 ^ tok0 -> r21, [513Ch], LE [6400h]
          (lwz 21 #x1C 14)
          (lwz 7 #x20 14) (xor 21 21 7)
          (lwz 7 #x28 14) (xor 21 21 7)
          (lwz 7 #x30 14) (xor 21 21 7)
          (xor 21 21 6)
          (lwz 7 #x0C 14) (xor 21 21 7)
          (stw 21 #x3C 14)
          (li 8 #x00) (stwbrx 21 17 8)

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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0290) (cmpw 7 9) (bne fail)

          ;; === Frame 1: Load CI8, CI4, IA8 textures and RGB565 / RGB5A3 TLUT palettes ===
          ;; 8x4 CI8 tiled texture (32 bytes) @ PA 00121000h (EA 80121000h)
          (lis 22 #x8012) (ori 22 22 #x1000)
          (lis 4 #x0202) (ori 4 4 #x0202) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #x1515) (ori 4 4 #x1515) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #x2A2A) (ori 4 4 #x2A2A) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #x3F3F) (ori 4 4 #x3F3F) (stw 4 #x14 22) (stw 4 #x1C 22)
          ;; 8x8 CI4 tiled texture (32 bytes) @ PA 00121100h (EA 80121100h)
          (lis 22 #x8012) (ori 22 22 #x1100)
          (lis 4 #x1D1D) (ori 4 4 #x6E6E)
          (stw 4 #x00 22) (stw 4 #x04 22) (stw 4 #x08 22) (stw 4 #x0C 22)
          (lis 4 #x9B9B) (ori 4 4 #xF3F3)
          (stw 4 #x10 22) (stw 4 #x14 22) (stw 4 #x18 22) (stw 4 #x1C 22)
          ;; 4x4 IA8 tiled texture (32 bytes) @ PA 00121200h (EA 80121200h)
          (lis 22 #x8012) (ori 22 22 #x1200)
          (lis 4 #x80E0) (ori 4 4 #x80E0) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #xC040) (ori 4 4 #xC040) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #x40F0) (ori 4 4 #x40F0) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #xFF20) (ori 4 4 #xFF20) (stw 4 #x14 22) (stw 4 #x1C 22)
          ;; RGB565 TLUT palette @ PA 00122000h (EA 80122000h)
          (lis 22 #x8012) (ori 22 22 #x2000)
          (lis 4 #x0000) (ori 4 4 #xF882) (sth 4 #x04 22)
          (lis 4 #x0000) (ori 4 4 #x07E4) (sth 4 #x2A 22)
          (lis 4 #x0000) (ori 4 4 #x113F) (sth 4 #x54 22)
          (lis 4 #x0000) (ori 4 4 #xFD20) (sth 4 #x7E 22)
          ;; 16-entry RGB5A3 TLUT palette @ PA 00123000h (EA 80123000h)
          (lis 22 #x8012) (ori 22 22 #x3000)
          (lis 4 #x0000) (ori 4 4 #x4F28) (sth 4 #x02 22)
          (lis 4 #x0000) (ori 4 4 #x83E8) (sth 4 #x0C 22)
          (lis 4 #x0000) (ori 4 4 #x5F80) (sth 4 #x12 22)
          (lis 4 #x0000) (ori 4 4 #x843F) (sth 4 #x1E 22)
          (lis 20 #xFFFF) (ori 20 20 #xFFFF))

        ;; Reset XF matrix 0 to identity, disable culling, enable 1 texgen, direct vertex format
        (gx-xf-insns #x0003 0)
        (gx-xf-insns #x0007 0)
        (gx-xf-insns #x103F 1)
        (gx-xf-insns #x1040 #x00000280)
        (gx-bp-insns #x00 #x000011)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x41 #x000018)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)

        ;; === Frame 1 Pass 1.1: CI8 8x4 RGB565 TLUT quad (z=120, blend off) ===
        (gx-bp-insns #x64 #x009100)
        (gx-bp-insns #x65 #x001002)
        (gx-bp-insns #x98 #x000402)
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x900C07)
        (gx-bp-insns #x94 #x009080)
        (gx-bp-insns #x30 #x000007)
        (gx-bp-insns #x31 #x000003)
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 120 0 0)
        (gx-vtx-uv-r20-insns 16 0 120 1 0)
        (gx-vtx-uv-r20-insns 16 16 120 1 1)
        (gx-vtx-uv-r20-insns 0 16 120 0 1)
        '(;; Peek ci8_tl @ (4,4) [FFFF1010h] and ci8_br @ (12,12) [FFFFA600h]
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x54 14)
          (ori 22 22 #xC030) (lwz 7 0 22) (stw 7 #x58 14)
          ;; Prepare solid background vertex color = 2040C0FFh
          (lis 20 #x2040) (ori 20 20 #xC0FF))

        ;; === Frame 1 Pass 1.2: Solid bg (z=100) + IA8 4x4 alpha-blended quad (z=80) ===
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 100 0 0)
        (gx-vtx-uv-r20-insns 16 0 100 1 0)
        (gx-vtx-uv-r20-insns 16 16 100 1 1)
        (gx-vtx-uv-r20-insns 0 16 100 0 1)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x5C 14))  ; [515Ch] = bg_px (FF2040C0h)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x0004B9)
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x300C03)
        (gx-bp-insns #x94 #x009090)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 80 0 0)
        (gx-vtx-uv-r20-insns 16 0 80 1 0)
        (gx-vtx-uv-r20-insns 16 16 80 1 1)
        (gx-vtx-uv-r20-insns 0 16 80 0 1)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x60 14))  ; [5160h] = ia8_tl (FF8090D0h)

        ;; === Frame 1 Pass 1.3: CI4 8x8 RGB5A3 TLUT alpha-blended quad (z=60) ===
        (gx-bp-insns #x64 #x009180)
        (gx-bp-insns #x65 #x000402)
        (gx-bp-insns #x98 #x000802)
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x801C07)
        (gx-bp-insns #x94 #x009088)
        (gx-bp-insns #x30 #x000007)
        (gx-bp-insns #x31 #x000007)
        '((li 4 #x80) (stb 4 0 18)
          (li 4 4) (sth 4 0 18))
        (gx-vtx-uv-r20-insns 0 0 60 0 0)
        (gx-vtx-uv-r20-insns 16 0 60 1 0)
        (gx-vtx-uv-r20-insns 16 16 60 1 1)
        (gx-vtx-uv-r20-insns 0 16 60 0 1)
        '(;; Peek all 4 EFB quadrants (ori avoids lwz sign-extend for offsets >= 8000h)
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x64 14)  ; [5164h] = ci4_tl (FFC850A6h)
          (lwz 7 #x4030 22) (stw 7 #x68 14)  ; [5168h] = ci4_tr (FF00FF42h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x6C 14)       ; [516Ch] = ci4_bl (FFCE803Ah)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x70 14))      ; [5170h] = ci4_br (FF0808FFh)

        ;; === Frame 1 Copy: EFB (8x8 @ 2,2) -> XFB1 (00200000h; BP #x4B=010000h, no clear) ===
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x010000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0291h & PE_FINISH
        (gx-bp-insns #x48 #x000291)
        (gx-bp-insns #x45 #x000002)
        '(;; Swap VI_TFBL = XFB1 (00200000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (lis 4 #x0020) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x40 14)    ; [5140h] = vi_tfbl1 (00200000h)
          ;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x44 14)    ; [5144h] = pe_sr1 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x48 14)    ; [5148h] = pe_tok1 (0291h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x50 14)                    ; [5150h] = pi_pe1 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x4C 14)    ; [514Ch] = pe_sr1_post (0003h)
          ;; Read XFB1[0] (8E9E8E75h) and verify XFB0[0] intact (6FB86F4Fh)
          (lis 22 #x8020)
          (lwz 6 0 22) (stw 6 #x74 14)       ; [5174h] = xfb1
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x78 14)       ; [5178h] = xfb0_after
          ;; Verify XFB1[0] != XFB0[0]
          (cmpw 6 7) (beq fail)
          ;; Compute f1_digest = ci8_tl ^ ci8_br ^ ia8_tl ^ ci4_tl ^ ci4_br ^ xfb1 ^ tok1
          (lwz 23 #x54 14)
          (lwz 7 #x58 14) (xor 23 23 7)
          (lwz 7 #x60 14) (xor 23 23 7)
          (lwz 7 #x64 14) (xor 23 23 7)
          (lwz 7 #x70 14) (xor 23 23 7)
          (xor 23 23 6)
          (lwz 7 #x48 14) (xor 23 23 7)
          (stw 23 #x7C 14)
          (li 8 #x04) (stwbrx 23 17 8)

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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0290) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches f0_digest ^ f1_digest
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x80 14)                    ; [5180h] = ack_combined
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

          ;; Final register & unified Frame 0 / Frame 1 assertions
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0290) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFFE0) (ori 9 9 #x4020) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFF20) (ori 9 9 #xE040) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 14) (lis 9 #xFFE0) (ori 9 9 #xA020) (cmpw 7 9) (bne fail)
          (lwz 7 #x34 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 14) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lwz 7 #x40 14) (lis 9 #x0020) (cmpw 7 9) (bne fail)
          (lwz 7 #x44 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x48 14) (cmpwi 7 #x0291) (bne fail)
          (lwz 7 #x4C 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x50 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x54 14) (lis 9 #xFFFF) (ori 9 9 #x1010) (cmpw 7 9) (bne fail)
          (lwz 7 #x58 14) (lis 9 #xFFFF) (ori 9 9 #xA600) (cmpw 7 9) (bne fail)
          (lwz 7 #x5C 14) (lis 9 #xFF20) (ori 9 9 #x40C0) (cmpw 7 9) (bne fail)
          (lwz 7 #x60 14) (lis 9 #xFF80) (ori 9 9 #x90D0) (cmpw 7 9) (bne fail)
          (lwz 7 #x64 14) (lis 9 #xFFC8) (ori 9 9 #x50A6) (cmpw 7 9) (bne fail)
          (lwz 7 #x68 14) (lis 9 #xFF00) (ori 9 9 #xFF42) (cmpw 7 9) (bne fail)
          (lwz 7 #x6C 14) (lis 9 #xFFCE) (ori 9 9 #x803A) (cmpw 7 9) (bne fail)
          (lwz 7 #x70 14) (lis 9 #xFF08) (ori 9 9 #x08FF) (cmpw 7 9) (bne fail)
          (lwz 7 #x74 14) (lis 9 #x8E9E) (ori 9 9 #x8E75) (cmpw 7 9) (bne fail)
          (lwz 7 #x78 14) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0290h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0290)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0290)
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
(let* ((dltl (sys.gc::gc-read32 #x0000511C))
       (dlbr (sys.gc::gc-read32 #x00005120))
       (ftl  (sys.gc::gc-read32 #x00005124))
       (ftr  (sys.gc::gc-read32 #x00005128))
       (fbl  (sys.gc::gc-read32 #x0000512C))
       (fbr  (sys.gc::gc-read32 #x00005130))
       (clr  (sys.gc::gc-read32 #x00005134)))
  (format t "gx-f0: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X xfb ~8,'0X~%"
          (sys.gc::gc-read32 #x00005100)
          (sys.gc::gc-read32 #x00005104)
          (sys.gc::gc-read32 #x00005108)
          (sys.gc::gc-read32 #x00005110)
          (sys.gc::gc-read32 #x0000510C)
          (sys.gc::gc-read32 #x00005114)
          (sys.gc::gc-read32 #x00005118)
          (sys.gc::gc-read32 #x00005138))
  (format t "gx-f0-px: dl ~8,'0X/~8,'0X fan ~8,'0X/~8,'0X/~8,'0X/~8,'0X cull 1 xfmtx 1 clr ~8,'0X cleared ~D~%"
          dltl dlbr ftl ftr fbl fbr clr (if (= clr #xFF102030) 1 0)))
(let* ((c8tl (sys.gc::gc-read32 #x00005154))
       (c8br (sys.gc::gc-read32 #x00005158))
       (bg   (sys.gc::gc-read32 #x0000515C))
       (ia8  (sys.gc::gc-read32 #x00005160))
       (tl1  (sys.gc::gc-read32 #x00005164))
       (tr1  (sys.gc::gc-read32 #x00005168))
       (bl1  (sys.gc::gc-read32 #x0000516C))
       (br1  (sys.gc::gc-read32 #x00005170))
       (xfb0 (sys.gc::gc-read32 #x00005138))
       (xfb1 (sys.gc::gc-read32 #x00005174))
       (x0af (sys.gc::gc-read32 #x00005178)))
  (format t "gx-f1: tfbl ~8,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X xfb ~8,'0X xfb0-after ~8,'0X diff ~D~%"
          (sys.gc::gc-read32 #x00005140)
          (sys.gc::gc-read32 #x00005144)
          (sys.gc::gc-read32 #x0000514C)
          (sys.gc::gc-read32 #x00005148)
          (sys.gc::gc-read32 #x00005150)
          xfb1 x0af (if (/= xfb1 xfb0) 1 0))
  (format t "gx-f1-px: ci8 ~8,'0X/~8,'0X bg ~8,'0X ia8 ~8,'0X ci4 ~8,'0X/~8,'0X/~8,'0X/~8,'0X distinct ~D~%"
          c8tl c8br bg ia8 tl1 tr1 bl1 br1
          (if (and (/= tl1 tr1) (/= tl1 bl1) (/= tl1 br1)
                   (/= tr1 bl1) (/= tr1 br1) (/= bl1 br1))
              1 0)))
(format t "stm-sync: f0 ~8,'0X f1 ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x00005180)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x00005180)) 1 0))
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
