;;;; wii_lle_live_gx_adv_shading_grand_milestone_batch305.lisp - Wii LLE Batch 305 (Grand Milestone):
;;;; Unified Broadway GX Advanced Shading Suite:
;;;;   - Dual-Light XF Light 0+1 + mat_src=1 (vertex material color)
;;;;   - XF TexCoord Matrix Transform (90-degree rotate) + 2-Stage TEV REG0
;;;;   - 4-Stage TEV (REG0/REG1/REG2/PREV) + TEV Compare R8_GT
;;;;   - Indirect Texturing (IND_CMD0 / IND_MTX0 / IREF)
;;;;   - Double-Buffered XFB0/XFB1 + EFB Copy-Clear + VI_TFBL Swap
;;;;   - Starlet Mini-IOS /dev/stm/immediate 4-Round IPC (B0070305h / ACK 5A5A0305h)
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

(defun gx-vtx-nrm-clr-insns (x y z nx ny nz rgba)
  (let ((hi (logand (ash rgba -16) #xFFFF))
        (lo (logand rgba #xFFFF)))
    `((li 4 ,x) (sth 4 0 18)
      (li 4 ,y) (sth 4 0 18)
      (li 4 ,z) (sth 4 0 18)
      (li 4 ,(logand nx #xFF)) (stb 4 0 18)
      (li 4 ,(logand ny #xFF)) (stb 4 0 18)
      (li 4 ,(logand nz #xFF)) (stb 4 0 18)
      (lis 4 ,hi) (ori 4 4 ,lo) (stw 4 0 18))))

(defun gx-vtx-1uv-r20-insns (x y z s0 tt0)
  `((li 4 ,x) (sth 4 0 18)
    (li 4 ,y) (sth 4 0 18)
    (li 4 ,z) (sth 4 0 18)
    (stw 20 0 18)
    (li 4 ,s0) (sth 4 0 18)
    (li 4 ,tt0) (sth 4 0 18)))

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0305h pass / DEAD0305h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070305h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: f0_digest    (69A4A987h)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: f1_digest    (AE2D1D27h)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (C789B4A0h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0305h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl0     (00100000h)   +48h: vi_tfbl1     (00200000h)
;;;     +04h: vi_dcr       (0005h)       +4Ch: pe_sr1       (000Fh)
;;;     +08h: pe_sr0       (000Fh)       +50h: pe_tok1      (0306h)
;;;     +0Ch: pe_tok0      (0305h)       +54h: pe_sr1_post  (0003h)
;;;     +10h: pe_sr0_post  (0003h)       +58h: pi_pe1       (0600h)
;;;     +14h: pi_pe0       (0600h)       +5Ch: tev4_tl      (FF17732Bh)
;;;     +18h: cp_sr        (000Ch)       +60h: tev4_tr      (FFB8A033h)
;;;     +1Ch: dl_tl        (FFE07030h)   +64h: tev4_bl      (FFC4273Fh)
;;;     +20h: dl_tr        (FF3090E0h)   +68h: tev4_br      (FF1F2383h)
;;;     +24h: dl_bl        (FFB5AAB5h)   +6Ch: ind_tl       (FFE0C020h)
;;;     +28h: dl_br        (FF386218h)   +70h: ind_tr       (FF3040F0h)
;;;     +2Ch: tm_tl        (FF209150h)   +74h: ind_bl       (FF20E040h)
;;;     +30h: tm_tr        (FF818140h)   +78h: ind_br       (FFF02030h)
;;;     +34h: tm_bl        (FF893048h)   +7Ch: xfb1         (AE35AE99h)
;;;     +38h: tm_br        (FF2840A9h)   +80h: xfb0_after   (69746953h)
;;;     +3Ch: clr_px_f0    (FF102030h)   +84h: f1_digest    (AE2D1D27h)
;;;     +40h: xfb0         (69746953h)   +88h: ack_combined (C789B4A0h)
;;;     +44h: f0_digest    (69A4A987h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway digest input buffer (LE: f0_digest, f1_digest)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0305h, f0_digest ^ f1_digest)
;;;   00100000h: XFB0 (Frame 0 display copy target)
;;;   00120000h: Base 4x4 RGBA8 texture (64 bytes, used by Pass 0.2, 1.1, 1.2 TEXMAP0)
;;;   00120100h: Bump 4x4 RGBA8 texture (64 bytes, used by Pass 1.2 TEXMAP1)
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
  (sys.gc::gc-write32 (+ #x00200000 (ash i 2)) 0))
(dotimes (i 128)
  (sys.gc::gc-write32 (+ #x00120000 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; fill EFB [0..15]x[0..15] with 0 and depth FFFFFFh.
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) 0)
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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0305))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070305h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070305))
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
;;      r21=f0_digest(69A4A987h), r23=f1_digest(AE2D1D27h).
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

          ;; === Write Texture 0 (base): 4x4 RGBA8 @ MEM1 PA 00120000h ===
          ;;     TL=(F0,20,30,FF) TR=(20,E0,40,FF) BL=(30,40,F0,FF) BR=(E0,C0,20,FF)
          (lis 22 #x8012)
          ;; AR planes (+00..+1F)
          (lis 4 #xFFF0) (ori 4 4 #xFFF0) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #xFF20) (ori 4 4 #xFF20) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #xFF30) (ori 4 4 #xFF30) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #xFFE0) (ori 4 4 #xFFE0) (stw 4 #x14 22) (stw 4 #x1C 22)
          ;; GB planes (+20..+3F)
          (lis 4 #x2030) (ori 4 4 #x2030) (stw 4 #x20 22) (stw 4 #x28 22)
          (lis 4 #xE040) (ori 4 4 #xE040) (stw 4 #x24 22) (stw 4 #x2C 22)
          (lis 4 #x40F0) (ori 4 4 #x40F0) (stw 4 #x30 22) (stw 4 #x38 22)
          (lis 4 #xC020) (ori 4 4 #xC020) (stw 4 #x34 22) (stw 4 #x3C 22)

          ;; === Write Texture 1 (bump map): 4x4 RGBA8 @ MEM1 PA 00120100h ===
          ;;     GX indirect reads A=S, B=T, G=U; bias=-128 -> A/B=C0 (+64,+2px), 40 (-64,-2px)
          (lis 22 #x8012) (ori 22 22 #x0100)
          ;; AR planes (+00..+1F) -> S offset in A
          (lis 4 #xC000) (ori 4 4 #xC000) (stw 4 #x00 22) (stw 4 #x08 22)
          (lis 4 #x4000) (ori 4 4 #x4000) (stw 4 #x04 22) (stw 4 #x0C 22)
          (lis 4 #xC000) (ori 4 4 #xC000) (stw 4 #x10 22) (stw 4 #x18 22)
          (lis 4 #x4000) (ori 4 4 #x4000) (stw 4 #x14 22) (stw 4 #x1C 22)
          ;; GB planes (+20..+3F) -> T offset in B
          (lis 4 #x00C0) (ori 4 4 #x00C0) (stw 4 #x20 22) (stw 4 #x28 22)
          (lis 4 #x00C0) (ori 4 4 #x00C0) (stw 4 #x24 22) (stw 4 #x2C 22)
          (lis 4 #x0040) (ori 4 4 #x0040) (stw 4 #x30 22) (stw 4 #x38 22)
          (lis 4 #x0040) (ori 4 4 #x0040) (stw 4 #x34 22) (stw 4 #x3C 22)

          ;; === Configure VI_TFBL = XFB0 (00100000h) + PE IRQ enables ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = vi_tfbl0
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = vi_dcr
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22))     ; PE_SR enable token & finish IRQs

        ;; =====================================================================
        ;; FRAME 0: Pass 0.1 (Dual-Light XF Light 0+1 + mat_src=1)
        ;;        + Pass 0.2 (XF TexCoord Matrix 90-deg rotate + 2-Stage TEV REG0)
        ;;        + EFB->XFB0 Copy-Clear
        ;; =====================================================================
        ;; --- Pass 0.1: Dual-Light XF Light 0+1 + mat_src=1 ---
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
        ;; Light 0 (XF #x0600..#x060F): warm red-orange D06020FFh, direction (0.0, 0.0, 1.0)
        (gx-xf-insns #x0603 #xD06020FF)
        (gx-xf-insns #x060D #x00000000)
        (gx-xf-insns #x060E #x00000000)
        (gx-xf-insns #x060F #x3F800000)
        ;; Light 1 (XF #x0610..#x061F): cool blue-cyan 2080D0FFh, direction (1.0, 0.0, 0.0)
        (gx-xf-insns #x0613 #x2080D0FF)
        (gx-xf-insns #x061D #x3F800000)
        (gx-xf-insns #x061E #x00000000)
        (gx-xf-insns #x061F #x00000000)
        ;; Color channel 0: mat_src=1 (vertex material), lighting=1, Light 0 + Light 1,
        ;; diff-fn=2 clamped, AMBIENT0=101010FFh, MATCOLOR0=FFFFFFFFh, ALPHA0 unlit reg mat alpha
        (gx-xf-insns #x1009 1)
        (gx-xf-insns #x100A #x101010FF)
        (gx-xf-insns #x100C #xFFFFFFFF)
        (gx-xf-insns #x100E #x0000010F)
        (gx-xf-insns #x1010 #x00000000)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 0)
        ;; BP scissor offset (0,0), scissor [0..15]x[0..15], GENMODE (0 tex, 1 col, 1 TEV stage)
        ;; ZMODE = LEQUAL + ZUPDATE (000017h), CMODE0 = 000018h, ALPHAFUNC = 3F0000h
        (gx-bp-insns #x59 #x02ACAB)
        (gx-bp-insns #x20 #x156156)
        (gx-bp-insns #x21 #x165165)
        (gx-bp-insns #x00 #x000010)
        (gx-bp-insns #x43 #x000000)
        (gx-bp-insns #x40 #x000017)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF3 #x3F0000)
        (gx-bp-insns #x28 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        (gx-bp-insns #xC0 #x08FFFA)
        (gx-bp-insns #xC1 #x08FFD0)
        ;; CP VCD_LO = 2A00h (direct POS + direct NRM + direct CLR0), VAT0_A = 00016407h
        (gx-cp-insns #x50 #x00002A00)
        (gx-cp-insns #x60 #x00000000)
        (gx-cp-insns #x70 #x00016407)
        (gx-cp-insns #x80 #x00000000)
        (gx-cp-insns #x90 #x00000000)
        ;; Q1 TL: NRM=(0,0,+64), CLR0=FFFFFFFFh -> FFE07030h
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-clr-insns 0 0 80 0 0 64 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 8 0 80 0 0 64 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 8 8 80 0 0 64 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 0 8 80 0 0 64 #xFFFFFFFF)
        ;; Q2 TR: NRM=(+64,0,0), CLR0=FFFFFFFFh -> FF3090E0h
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-clr-insns 8 0 80 64 0 0 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 16 0 80 64 0 0 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 16 8 80 64 0 0 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 8 8 80 64 0 0 #xFFFFFFFF)
        ;; Q3 BL: NRM=(+44,0,+44), CLR0=FFFFFFFFh -> FFB5AAB5h
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-clr-insns 0 8 80 44 0 44 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 8 8 80 44 0 44 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 8 16 80 44 0 44 #xFFFFFFFF)
        (gx-vtx-nrm-clr-insns 0 16 80 44 0 44 #xFFFFFFFF)
        ;; Q4 BR: NRM=(0,0,+64), CLR0=40E080FFh -> FF386218h
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-nrm-clr-insns 8 8 80 0 0 64 #x40E080FF)
        (gx-vtx-nrm-clr-insns 16 8 80 0 0 64 #x40E080FF)
        (gx-vtx-nrm-clr-insns 16 16 80 0 0 64 #x40E080FF)
        (gx-vtx-nrm-clr-insns 8 16 80 0 0 64 #x40E080FF)
        ;; Save Pass 0.1 dual-light quadrant pixels
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x1C 14)   ; [511Ch] = dl_tl @ (4,4)   (FFE07030h)
          (lwz 7 #x4030 22) (stw 7 #x20 14)   ; [5120h] = dl_tr @ (12,4)  (FF3090E0h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x24 14)       ; [5124h] = dl_bl @ (4,12)  (FFB5AAB5h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x28 14)       ; [5128h] = dl_br @ (12,12) (FF386218h)
          ;; Vertex color (unused by TEV, kept white)
          (lis 20 #xFFFF) (ori 20 20 #xFFFF))

        ;; --- Pass 0.2: XF TexCoord Matrix 90-deg rotate + 2-Stage TEV REG0 ---
        ;; XF TexCoord Matrix 0 at tmi0=3 (XF 12..19): S' = -T + 1.0, T' = S
        (gx-xf-insns 12 0) (gx-xf-insns 13 #xBF800000) (gx-xf-insns 14 0) (gx-xf-insns 15 #x3F800000)
        (gx-xf-insns 16 #x3F800000) (gx-xf-insns 17 0) (gx-xf-insns 18 0) (gx-xf-insns 19 0)
        ;; XF #x1018 MATRIXINDEXA: pmi=0, tmi0=3 (3 << 6 = 000000C0h)
        (gx-xf-insns #x1018 #x000000C0)
        ;; Reset color channel 0 to unlit vertex color; 1 texgen (TEX0=src5, proj=0, dualtex off)
        (gx-xf-insns #x1009 1) (gx-xf-insns #x100E 1) (gx-xf-insns #x1010 1)
        (gx-xf-insns #x1012 0)
        (gx-xf-insns #x103F 1)
        (gx-xf-insns #x1040 #x00000280)
        ;; GENMODE = 000411h (1 texgen, 1 col, 2 TEV stages), PE_ZMODE = ALWAYS (00001Fh)
        (gx-bp-insns #x00 #x000411)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF1 #x000000)
        (gx-bp-insns #xF3 #x3F0000)
        ;; Texture unit 0: clamp S/T, nearest mag, 4x4 RGBA8 (fmt=6), PA 00120000h >> 5 = 009000h
        (gx-bp-insns #x80 #x000000)
        (gx-bp-insns #x88 #x600C03)
        (gx-bp-insns #x94 #x009000)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        ;; Preload TEV PREV register (bit 23 = 0): R=20h, G=40h, B=60h, A=80h
        (gx-bp-insns #xE0 #x080020)
        (gx-bp-insns #xE1 #x040060)
        ;; Stage 0: TEXC -> REG0, TEXA -> REG0.a; Stage 1: lerp(CPREV, C0, APREV) -> PREV
        (gx-bp-insns #xC0 #x48FFF8)
        (gx-bp-insns #xC1 #x48FFC0)
        (gx-bp-insns #xC2 #x08021F)
        (gx-bp-insns #xC3 #x08FF90)
        ;; CP VCD_LO/HI, VAT0 A/B/C (pos s16 XYZ, col0 RGBA8, tex0 s16 ST shift=0)
        (gx-cp-insns #x50 #x00002200)
        (gx-cp-insns #x60 #x00000001)
        (gx-cp-insns #x70 #x00E14007)
        (gx-cp-insns #x80 #x00000007)
        (gx-cp-insns #x90 #x00000000)
        ;; Draw 16x16 quad with standard UVs (0,0)-(1,0)-(1,1)-(0,1) transformed by XF texmtx0
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-1uv-r20-insns 0 0 80 0 0)
        (gx-vtx-1uv-r20-insns 16 0 80 1 0)
        (gx-vtx-1uv-r20-insns 16 16 80 1 1)
        (gx-vtx-1uv-r20-insns 0 16 80 0 1)
        ;; Save Pass 0.2 texmtx+REG0 quadrant pixels (before copy-clear!)
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x2C 14)   ; [512Ch] = tm_tl @ (4,4)   (FF209150h)
          (lwz 7 #x4030 22) (stw 7 #x30 14)   ; [5130h] = tm_tr @ (12,4)  (FF818140h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x34 14)       ; [5134h] = tm_bl @ (4,12)  (FF893048h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x38 14))      ; [5138h] = tm_br @ (12,12) (FF2840A9h)

        ;; Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h) WITH clear (BP #x52 = 004803h, clr=FF102030h)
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
        ;; Emit PE_TOKEN=0305h & PE_FINISH
        (gx-bp-insns #x48 #x000305)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr0 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok0 (0305h)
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
          (lwz 7 #x4010 22) (stw 7 #x3C 14)   ; [513Ch] = clr_px_f0 (FF102030h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x40 14)       ; [5140h] = xfb0 (69746953h)
          ;; Compute f0_digest = dl_tl ^ dl_br ^ tm_tl ^ tm_br ^ xfb0 ^ 0305h
          (lwz 21 #x1C 14)
          (lwz 6 #x28 14) (xor 21 21 6)
          (lwz 6 #x2C 14) (xor 21 21 6)
          (lwz 6 #x38 14) (xor 21 21 6)
          (lwz 6 #x40 14) (xor 21 21 6)
          (xori 21 21 #x0305)
          (stw 21 #x44 14)                   ; [5144h] = f0_digest (69A4A987h)
          (li 8 #x00) (stwbrx 21 17 8))      ; [6400h] = f0_digest (LE)

        ;; =====================================================================
        ;; FRAME 1: Pass 1.1 (4-Stage TEV REG0/REG1/REG2/PREV + R8_GT Compare)
        ;;        + Pass 1.2 (Indirect Texturing IND_CMD0/IND_MTX0/IREF)
        ;;        + EFB->XFB1 + VI_TFBL Swap
        ;; =====================================================================
        ;; --- Pass 1.1: 4-Stage TEV + R8_GT Compare (keeps XF TexCoord matrix from Pass 0.2!) ---
        ;; GENMODE = 000C11h (1 texgen, 1 col, num_tev=3 -> 4 stages), PE_ZMODE = ALWAYS (00001Fh)
        (gx-bp-insns #x00 #x000C11)
        (gx-bp-insns #x40 #x00001F)
        (gx-bp-insns #x41 #x000018)
        (gx-bp-insns #xF1 #x000000)
        (gx-bp-insns #xF3 #x3F0000)
        ;; TREF0: stage 0 (en=1, tc=0, map=0, chan=0), TREF1: stages 2..3 (en=0)
        (gx-bp-insns #x28 #x000040)
        (gx-bp-insns #x29 #x000000)
        ;; Swap table 0 identity; stage 3 kc=12 -> K0 (12 << 14 = 030000h)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x03000E)
        ;; Preload TEV REG1: (20,30,40,FF), REG2: (80,00,00,FF), K0: (10,08,18,00)
        (gx-bp-insns #xE4 #x0FF020)
        (gx-bp-insns #xE5 #x030040)
        (gx-bp-insns #xE6 #x0FF080)
        (gx-bp-insns #xE7 #x000000)
        (gx-bp-insns #xE0 #x800010)
        (gx-bp-insns #xE1 #x808018)
        ;; Stage 0: TEXC -> REG0; Stage 1: lerp(C1, C0, HALF) -> REG1
        (gx-bp-insns #xC0 #x48FFF8)
        (gx-bp-insns #xC1 #x48FFC0)
        (gx-bp-insns #xC2 #x8842DF)
        (gx-bp-insns #xC3 #x88FF90)
        ;; Stage 2: C0 + (C0.R > C2.R ? C1 : 0) [R8_GT, s11 unclamped] -> PREV
        (gx-bp-insns #xC4 #x032642)
        (gx-bp-insns #xC5 #x08FF90)
        ;; Stage 3: (CPREV + K0) >> 1 [scale=3, clamp=1] -> PREV
        (gx-bp-insns #xC6 #x38FCE0)
        (gx-bp-insns #xC7 #x08FF90)
        ;; Draw 16x16 quad with standard UVs transformed by XF texmtx0
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-1uv-r20-insns 0 0 80 0 0)
        (gx-vtx-1uv-r20-insns 16 0 80 1 0)
        (gx-vtx-1uv-r20-insns 16 16 80 1 1)
        (gx-vtx-1uv-r20-insns 0 16 80 0 1)
        ;; Save Pass 1.1 4-stage TEV + R8_GT compare quadrant pixels
        '((lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x5C 14)   ; [515Ch] = tev4_tl @ (4,4)   (FF17732Bh)
          (lwz 7 #x4030 22) (stw 7 #x60 14)   ; [5160h] = tev4_tr @ (12,4)  (FFB8A033h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x64 14)       ; [5164h] = tev4_bl @ (4,12)  (FFC4273Fh)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x68 14))      ; [5168h] = tev4_br @ (12,12) (FF1F2383h)

        ;; --- Pass 1.2: Indirect Texturing (IND_CMD0 / IND_MTX0 / IREF) ---
        ;; Reset XF #x1018 MATRIXINDEXA: pmi=0, tmi0=0 (identity texmtx)
        (gx-xf-insns #x1018 #x00000000)
        ;; GENMODE = 010011h (1 tex, 1 col, 1 tev, 1 ind), PE_ZMODE = ALWAYS (00001Fh)
        (gx-bp-insns #x00 #x010011)
        (gx-bp-insns #x40 #x00001F)
        ;; Bind TEXMAP1 bump map: 4x4 RGBA8 (fmt=6), PA 00120100h >> 5 = 009008h
        (gx-bp-insns #x81 #x000000)
        (gx-bp-insns #x89 #x600C03)
        (gx-bp-insns #x95 #x009008)
        (gx-bp-insns #x30 #x000003)
        (gx-bp-insns #x31 #x000003)
        ;; IREF: ind stage 0 uses icoord=0, imap=1 -> 000001h; TREF0 -> 000040h
        (gx-bp-insns #x27 #x000001)
        (gx-bp-insns #x28 #x000040)
        ;; IND_CMD0: bt=0, fmt=0 (8-bit), bias=3 (S,T -128), mid=1 (IND_MTX0) -> 000230h
        (gx-bp-insns #x10 #x000230)
        ;; IND_MTX0: m00=256, m11=256, sexp=14 (se0=2, se1=3, se2=0)
        (gx-bp-insns #x06 #x800100)
        (gx-bp-insns #x07 #xC80000)
        (gx-bp-insns #x08 #x000000)
        (gx-bp-insns #xF6 #x000004)
        (gx-bp-insns #xF7 #x00000E)
        ;; Stage 0: TEXC -> PREV, TEXA -> PREV.a
        (gx-bp-insns #xC0 #x08FFF8)
        (gx-bp-insns #xC1 #x08FFC0)
        ;; Draw 16x16 quad with standard UVs (0,0)-(1,0)-(1,1)-(0,1)
        '((li 4 #x80) (stb 4 0 18) (li 4 4) (sth 4 0 18))
        (gx-vtx-1uv-r20-insns 0 0 80 0 0)
        (gx-vtx-1uv-r20-insns 16 0 80 1 0)
        (gx-vtx-1uv-r20-insns 16 16 80 1 1)
        (gx-vtx-1uv-r20-insns 0 16 80 0 1)

        ;; Copy EFB (8x8 @ 2,2) -> XFB1 (00200000h) without clear (BP #x52 = 004003h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x010000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0306h & PE_FINISH
        (gx-bp-insns #x48 #x000306)
        (gx-bp-insns #x45 #x000002)
        '(;; Swap VI_TFBL = XFB1 (00200000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (lis 4 #x0020) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x48 14)    ; [5148h] = vi_tfbl1 (00200000h)
          ;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x4C 14)    ; [514Ch] = pe_sr1 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x50 14)    ; [5150h] = pe_tok1 (0306h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x58 14)                    ; [5158h] = pi_pe1 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x54 14)    ; [5154h] = pe_sr1_post (0003h)
          ;; Save Pass 1.2 indirect texturing quadrant pixels
          (lis 22 #xC800)
          (lwz 7 #x4010 22) (stw 7 #x6C 14)   ; [516Ch] = ind_tl @ (4,4)   (FFE0C020h)
          (lwz 7 #x4030 22) (stw 7 #x70 14)   ; [5170h] = ind_tr @ (12,4)  (FF3040F0h)
          (lis 22 #xC800) (ori 22 22 #xC010)
          (lwz 7 0 22) (stw 7 #x74 14)       ; [5174h] = ind_bl @ (4,12)  (FF20E040h)
          (lis 22 #xC800) (ori 22 22 #xC030)
          (lwz 7 0 22) (stw 7 #x78 14)       ; [5178h] = ind_br @ (12,12) (FFF02030h)
          ;; Read XFB1[0] and re-read XFB0[0] to confirm double-buffering isolation
          (lis 22 #x8020)
          (lwz 7 0 22) (stw 7 #x7C 14)       ; [517Ch] = xfb1 (AE35AE99h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x80 14)       ; [5180h] = xfb0_after (69746953h)
          ;; Compute f1_digest = tev4_tl ^ tev4_br ^ ind_tl ^ ind_br ^ xfb1 ^ 0306h
          (lwz 23 #x5C 14)
          (lwz 6 #x68 14) (xor 23 23 6)
          (lwz 6 #x6C 14) (xor 23 23 6)
          (lwz 6 #x78 14) (xor 23 23 6)
          (lwz 6 #x7C 14) (xor 23 23 6)
          (xori 23 23 #x0306)
          (stw 23 #x84 14)                   ; [5184h] = f1_digest (AE2D1D27h)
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0305) (cmpw 7 9) (bne fail)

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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0305) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches f0_digest ^ f1_digest
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x88 14)                    ; [5188h] = ack_combined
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

          ;; Final register & GX Advanced Shading Grand Milestone telemetry assertions
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0305) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFFE0) (ori 9 9 #x7030) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #xFF30) (ori 9 9 #x90E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x24 14) (lis 9 #xFFB5) (ori 9 9 #xAAB5) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (lis 9 #xFF38) (ori 9 9 #x6218) (cmpw 7 9) (bne fail)
          (lwz 7 #x2C 14) (lis 9 #xFF20) (ori 9 9 #x9150) (cmpw 7 9) (bne fail)
          (lwz 7 #x30 14) (lis 9 #xFF81) (ori 9 9 #x8140) (cmpw 7 9) (bne fail)
          (lwz 7 #x34 14) (lis 9 #xFF89) (ori 9 9 #x3048) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 14) (lis 9 #xFF28) (ori 9 9 #x40A9) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 14) (lis 9 #xFF10) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x40 14) (lis 9 #x6974) (ori 9 9 #x6953) (cmpw 7 9) (bne fail)
          (lwz 7 #x48 14) (lis 9 #x0020) (cmpw 7 9) (bne fail)
          (lwz 7 #x4C 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x50 14) (cmpwi 7 #x0306) (bne fail)
          (lwz 7 #x54 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x58 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x5C 14) (lis 9 #xFF17) (ori 9 9 #x732B) (cmpw 7 9) (bne fail)
          (lwz 7 #x60 14) (lis 9 #xFFB8) (ori 9 9 #xA033) (cmpw 7 9) (bne fail)
          (lwz 7 #x64 14) (lis 9 #xFFC4) (ori 9 9 #x273F) (cmpw 7 9) (bne fail)
          (lwz 7 #x68 14) (lis 9 #xFF1F) (ori 9 9 #x2383) (cmpw 7 9) (bne fail)
          (lwz 7 #x6C 14) (lis 9 #xFFE0) (ori 9 9 #xC020) (cmpw 7 9) (bne fail)
          (lwz 7 #x70 14) (lis 9 #xFF30) (ori 9 9 #x40F0) (cmpw 7 9) (bne fail)
          (lwz 7 #x74 14) (lis 9 #xFF20) (ori 9 9 #xE040) (cmpw 7 9) (bne fail)
          (lwz 7 #x78 14) (lis 9 #xFFF0) (ori 9 9 #x2030) (cmpw 7 9) (bne fail)
          (lwz 7 #x7C 14) (lis 9 #xAE35) (ori 9 9 #xAE99) (cmpw 7 9) (bne fail)
          (lwz 7 #x80 14) (lis 9 #x6974) (ori 9 9 #x6953) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0305h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0305)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0305)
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
(let* ((dltl  (sys.gc::gc-read32 #x0000511C))
       (dltr  (sys.gc::gc-read32 #x00005120))
       (dlbl  (sys.gc::gc-read32 #x00005124))
       (dlbr  (sys.gc::gc-read32 #x00005128))
       (tmtl  (sys.gc::gc-read32 #x0000512C))
       (tmtr  (sys.gc::gc-read32 #x00005130))
       (tmbl  (sys.gc::gc-read32 #x00005134))
       (tmbr  (sys.gc::gc-read32 #x00005138))
       (clrf  (sys.gc::gc-read32 #x0000513C))
       (xfb0  (sys.gc::gc-read32 #x00005140)))
  (format t "gx-f0: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X xfb ~8,'0X clr ~8,'0X cleared ~D~%"
          (sys.gc::gc-read32 #x00005100)
          (sys.gc::gc-read32 #x00005104)
          (sys.gc::gc-read32 #x00005108)
          (sys.gc::gc-read32 #x00005110)
          (sys.gc::gc-read32 #x0000510C)
          (sys.gc::gc-read32 #x00005114)
          (sys.gc::gc-read32 #x00005118)
          xfb0 clrf (if (= clrf #xFF102030) 1 0))
  (format t "gx-f0-px: dl ~8,'0X/~8,'0X/~8,'0X/~8,'0X tm ~8,'0X/~8,'0X/~8,'0X/~8,'0X ok ~D~%"
          dltl dltr dlbl dlbr tmtl tmtr tmbl tmbr
          (if (and (= (length (remove-duplicates (list dltl dltr dlbl dlbr))) 4)
                   (= (length (remove-duplicates (list tmtl tmtr tmbl tmbr))) 4))
              1 0)))
(let* ((t4tl  (sys.gc::gc-read32 #x0000515C))
       (t4tr  (sys.gc::gc-read32 #x00005160))
       (t4bl  (sys.gc::gc-read32 #x00005164))
       (t4br  (sys.gc::gc-read32 #x00005168))
       (indtl (sys.gc::gc-read32 #x0000516C))
       (indtr (sys.gc::gc-read32 #x00005170))
       (indbl (sys.gc::gc-read32 #x00005174))
       (indbr (sys.gc::gc-read32 #x00005178))
       (xfb0  (sys.gc::gc-read32 #x00005140))
       (xfb1  (sys.gc::gc-read32 #x0000517C))
       (x0af  (sys.gc::gc-read32 #x00005180)))
  (format t "gx-f1: tfbl ~8,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X xfb ~8,'0X xfb0-after ~8,'0X diff ~D~%"
          (sys.gc::gc-read32 #x00005148)
          (sys.gc::gc-read32 #x0000514C)
          (sys.gc::gc-read32 #x00005154)
          (sys.gc::gc-read32 #x00005150)
          (sys.gc::gc-read32 #x00005158)
          xfb1 x0af (if (/= xfb1 xfb0) 1 0))
  (format t "gx-f1-px: tev4 ~8,'0X/~8,'0X/~8,'0X/~8,'0X ind ~8,'0X/~8,'0X/~8,'0X/~8,'0X ok ~D~%"
          t4tl t4tr t4bl t4br indtl indtr indbl indbr
          (if (and (= (length (remove-duplicates (list t4tl t4tr t4bl t4br))) 4)
                   (= (length (remove-duplicates (list indtl indtr indbl indbr))) 4))
              1 0)))
(format t "stm-sync: f0 ~8,'0X f1 ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x00005188)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x00005188)) 1 0))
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
