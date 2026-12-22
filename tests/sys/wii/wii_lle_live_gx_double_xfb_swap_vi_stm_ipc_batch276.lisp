;;;; wii_lle_live_gx_double_xfb_swap_vi_stm_ipc_batch276.lisp - Wii LLE Batch 276:
;;;; Live Dual-CPU Double-Buffered GX Frame Rendering (EFB -> XFB0 / XFB1 Swap) +
;;;; VI_TFBL Swap + PE_TOKEN (#x0276 / #x1276) + Starlet Mini-IOS /dev/stm/immediate
;;;; VSync/IPC Sync.
;;;;
;;;;   - Frame 0 (XFB0 = 00100000h):
;;;;       * Broadway submits Triangle 0 (RGBA8 2080E0FFh, z=100), copies EFB (8x8 @ 2,2)
;;;;         to XFB0 (00100000h), emits PE_TOKEN=0276h & PE_FINISH, sets VI_TFBL=00100000h,
;;;;         verifies efb0=FF2080E0h & xfb0=6FB86F4Fh, computes f0 = efb0 ^ xfb0 ^ tok0
;;;;         (9098EDD9h), and notifies Starlet over IPC (/dev/stm/immediate ioctl 6002h).
;;;;   - Frame 1 (XFB1 = 00200000h):
;;;;       * Broadway draws Triangle 1 (RGBA8 E04020FFh, z=50, ZMODE ALWAYS) overwriting EFB,
;;;;         copies EFB (8x8 @ 2,2) to XFB1 (00200000h), emits PE_TOKEN=1276h & PE_FINISH,
;;;;         swaps VI_TFBL=00200000h, verifies efb1=FFE04020h & xfb1=6D5A6DC8h, verifies
;;;;         efb1 != efb0, xfb1 != xfb0, and XFB0 stays intact (6FB86F4Fh).
;;;;       * Computes f1 = efb1 ^ xfb1 ^ tok1 (92BA3F9Eh) and notifies Starlet over IPC.
;;;;   - Starlet Mini-IOS /dev/stm/immediate (fd=8, 4 IPC rounds: OPEN / IOCTL f0 / IOCTL f1 / CLOSE):
;;;;       * Receives both frame digests, computes combined = f0 ^ f1 (0222D247h),
;;;;         replies with ACK (5A5A0276h) + combined XOR in MEM1[6480h..6487h].
;;;;   - Broadway verifies both IPC replies, combined ACK, and stamps verify=600D0276h into MEM1[4010h].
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
;;;   00004000h: IPC mailbox & verify
;;;     +00h: reply_ptr    (LE, #x500)
;;;     +04h: ipc_done     (LE, #x500)
;;;     +08h: round_count  (LE, #x500 -> 4)
;;;     +10h: verify       (BE, 600D0276h pass / DEAD0276h fail)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h: ios_boot     (B0070276h)   +1Ch: fd_open      (0)
;;;     +04h: rst_post     (FFFFFFFFh)   +20h: last_cmd     (2)
;;;     +08h: ahbprot_pre  (00000000h)   +24h: f0_digest    (9098EDD9h)
;;;     +0Ch: ahbprot_post (FFFFFFFFh)   +28h: f1_digest    (92BA3F9Eh)
;;;     +10h: open_count   (1)           +2Ch: combined_xor (0222D247h)
;;;     +14h: ioctl_count  (2)           +30h: ack_token    (5A5A0276h)
;;;     +18h: close_count  (1)
;;;   00005100h: Broadway GX / PE / VI telemetry buffer (BE)
;;;     +00h: vi_tfbl0     (00100000h)   +28h: pe_sr1       (000Fh)
;;;     +04h: vi_dcr       (0005h)       +2Ch: pe_tok1      (1276h)
;;;     +08h: pe_sr0       (000Fh)       +30h: pe_sr1_post  (0003h)
;;;     +0Ch: pe_tok0      (0276h)       +34h: pi_pe1       (0600h)
;;;     +10h: pe_sr0_post  (0003h)       +38h: efb1         (FFE04020h)
;;;     +14h: pi_pe0       (0600h)       +3Ch: xfb1         (6D5A6DC8h)
;;;     +18h: cp_sr        (000Ch)       +40h: xfb0_after   (6FB86F4Fh)
;;;     +1Ch: efb0         (FF2080E0h)   +44h: f0_digest    (9098EDD9h)
;;;     +20h: xfb0         (6FB86F4Fh)   +48h: f1_digest    (92BA3F9Eh)
;;;     +24h: vi_tfbl1     (00200000h)   +4Ch: ack_combined (0222D247h)
;;;   00006000h..000060FFh: 4 IPC command structs (40h bytes each, LE)
;;;   00006400h..00006407h: Broadway frame digest input buffer (LE: f0, f1)
;;;   00006480h..00006487h: Starlet ACK output buffer (LE: 5A5A0276h, f0 ^ f1)
;;;   00100000h: XFB0 (Frame 0 display copy target)
;;;   00200000h: XFB1 (Frame 1 display copy target)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), GX telemetry (5100h),
;; IPC/digest buffers (6000h..64FFh), and both XFB targets (100000h & 200000h).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 320)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0)
  (sys.gc::gc-write32 (+ #x00200000 (ash i 2)) 0))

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
         #xE3A04101 #xE58A4038 #xE25EF004 #x0D800000 #x00005000 #x53544D30 #x00006002 #x5A5A0276))
      (off #x080))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet main @ SRAM 380h..3DFh (24 words):
;;    ios_boot=B0070276h, enable IPC IRQ, unmask CPSR (0x53),
;;    release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, then WFI loop.
(let ((main-words
       '(#xE59FA04C #xE59F704C #xE59F104C #xE5871000 #xE3A02010 #xE58A200C #xE3A02101 #xE58A203C
         #xE321F053 #xE59A2194 #xE3822020 #xE58A2194 #xE5872004 #xE59A3064 #xE5873008 #xE3E02000
         #xE58A2064 #xE59A3064 #xE587300C #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000 #xB0070276))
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
;;      r17=in_buf(80006400h), r18=wgp(CC008000h), r19=ack_buf(80006480h).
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

          ;; === Frame 0: VI_TFBL = XFB0 (00100000h) + PE enable ===
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)      ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)     ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 14)    ; [5100h] = VI_TFBL0
          (lhz 7 #x02 22) (stw 7 #x04 14)    ; [5104h] = VI_DCR
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (li 4 #x0003) (sth 4 #x0A 22)      ; PE_SR enable token & finish IRQs
          ;; Load Triangle 0 vertex color RGBA8 = 2080E0FFh into r20
          (lis 20 #x2080) (ori 20 20 #xE0FF))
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
        ;; BP scissor, genmode, PE_CONTROL, ZMODE (LEQUAL), blend, alpha compare, TEV0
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
        ;; Draw Triangle 0: (0,0)-(15,0)-(0,15) at z=100, color 2080E0FFh
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; Copy EFB (8x8 @ 2,2) -> XFB0 (00100000h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=0276h & PE_FINISH
        (gx-bp-insns #x48 #x000276)
        (gx-bp-insns #x45 #x000002)
        '(;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x08 14)    ; [5108h] = pe_sr0 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x0C 14)    ; [510Ch] = pe_tok0 (0276h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x14 14)                    ; [5114h] = pi_pe0 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x10 14)    ; [5110h] = pe_sr0_post (0003h)
          ;; Read CP_SR (CC000000h)
          (lis 22 #xCC00)
          (lhz 7 #x00 22) (stw 7 #x18 14)    ; [5118h] = cp_sr (000Ch)
          ;; Peek EFB0 pixel (5,5) at C8005014h and XFB0 at 80100000h
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x1C 14) ; [511Ch] = efb0 (FF2080E0h)
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x20 14)     ; [5120h] = xfb0 (6FB86F4Fh)
          ;; Compute f0_digest = efb0 ^ xfb0 ^ tok0 and store to [5144h] & LE [6400h]
          (xor 6 21 23)
          (lwz 7 #x0C 14)
          (xor 6 6 7)
          (stw 6 #x44 14)
          (li 8 #x00) (stwbrx 6 17 8)

          ;; === Round 2: IOS_IOCTL /dev/stm/immediate 6002h (Frame 0 sync) @ 6040h ===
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0276) (cmpw 7 9) (bne fail)

          ;; === Frame 1: Triangle 1 (E04020FFh, z=50, ZMODE ALWAYS) -> XFB1 (00200000h) ===
          (lis 20 #xE040) (ori 20 20 #x20FF))
        ;; ZMODE ALWAYS + depth update so Triangle 1 cleanly overwrites EFB
        (gx-bp-insns #x40 #x00001F)
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 50)
        (gx-vtx-r20-insns 15 0 50)
        (gx-vtx-r20-insns 0 15 50)
        ;; Copy EFB (8x8 @ 2,2) -> XFB1 (00200000h; BP 4B = 010000h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x010000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Emit PE_TOKEN=1276h & PE_FINISH
        (gx-bp-insns #x48 #x001276)
        (gx-bp-insns #x45 #x000002)
        '(;; Swap VI_TFBL = XFB1 (00200000h)
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (lis 4 #x0020) (stw 4 #x1C 22)
          (lwz 7 #x1C 22) (stw 7 #x24 14)    ; [5124h] = vi_tfbl1 (00200000h)
          ;; Read PE_SR, PE_TOKEN, PI_INTSR PE bits, W1C PE_SR status bits
          (lis 22 #xCC00) (ori 22 22 #x1000)
          (lhz 7 #x0A 22) (stw 7 #x28 14)    ; [5128h] = pe_sr1 (000Fh)
          (lhz 7 #x0E 22) (stw 7 #x2C 14)    ; [512Ch] = pe_tok1 (1276h)
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (lwz 7 0 3) (andi. 7 7 #x0600)
          (stw 7 #x34 14)                    ; [5134h] = pi_pe1 (0600h)
          (li 4 #x000F) (sth 4 #x0A 22)      ; W1C bits 2..3, keep enables 0..1
          (lhz 7 #x0A 22) (stw 7 #x30 14)    ; [5130h] = pe_sr1_post (0003h)
          ;; Peek EFB1 pixel (5,5), XFB1 (80200000h), and re-read XFB0 (80100000h)
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x38 14) ; [5138h] = efb1 (FFE04020h)
          (lis 22 #x8020)
          (lwz 23 0 22) (stw 23 #x3C 14)     ; [513Ch] = xfb1 (6D5A6DC8h)
          (lis 22 #x8010)
          (lwz 7 0 22) (stw 7 #x40 14)       ; [5140h] = xfb0_after (6FB86F4Fh)
          ;; Verify efb1 != efb0, xfb1 != xfb0, and xfb0 stays intact
          (lwz 6 #x1C 14) (cmpw 21 6) (beq fail)
          (lwz 6 #x20 14) (cmpw 23 6) (beq fail)
          (cmpw 7 6) (bne fail)
          ;; Compute f1_digest = efb1 ^ xfb1 ^ tok1 and store to [5148h] & LE [6404h]
          (xor 6 21 23)
          (lwz 7 #x2C 14)
          (xor 6 6 7)
          (stw 6 #x48 14)
          (li 8 #x04) (stwbrx 6 17 8)

          ;; === Round 3: IOS_IOCTL /dev/stm/immediate 6002h (Frame 1 sync) @ 6080h ===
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
          (li 8 #x00) (lwbrx 7 19 8) (lis 9 #x5A5A) (ori 9 9 #x0276) (cmpw 7 9) (bne fail)
          ;; Verify combined XOR ACK matches f0 ^ f1
          (li 8 #x04) (lwbrx 7 19 8)
          (stw 7 #x4C 14)                    ; [514Ch] = ack_combined
          (lwz 6 #x44 14) (lwz 9 #x48 14) (xor 6 6 9)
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

          ;; Final register & telemetry assertions before stamping pass verify
          (lwz 7 #x00 14) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 14) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x0C 14) (cmpwi 7 #x0276) (bne fail)
          (lwz 7 #x10 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x14 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x18 14) (cmpwi 7 #x000C) (bne fail)
          (lwz 7 #x24 14) (lis 9 #x0020) (cmpw 7 9) (bne fail)
          (lwz 7 #x28 14) (cmpwi 7 #x000F) (bne fail)
          (lwz 7 #x2C 14) (cmpwi 7 #x1276) (bne fail)
          (lwz 7 #x30 14) (cmpwi 7 #x0003) (bne fail)
          (lwz 7 #x34 14) (cmpwi 7 #x0600) (bne fail)
          (lwz 7 #x1C 14) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x20 14) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lwz 7 #x38 14) (lis 9 #xFFE0) (ori 9 9 #x4020) (cmpw 7 9) (bne fail)
          (lwz 7 #x3C 14) (lis 9 #x6D5A) (ori 9 9 #x6DC8) (cmpw 7 9) (bne fail)
          (lwz 7 #x40 14) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Stamp pass verify = 600D0276h (BE) into MEM1[4010h]
          (lis 9 #x600D) (ori 9 9 #x0276)
          (stw 9 #x10 15)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0276)
          (stw 9 #x10 15)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 6. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 65536 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C))
(format t "gx-f0: tfbl ~8,'0X dcr ~4,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X cp ~4,'0X efb ~8,'0X xfb ~8,'0X~%"
        (sys.gc::gc-read32 #x00005100)
        (sys.gc::gc-read32 #x00005104)
        (sys.gc::gc-read32 #x00005108)
        (sys.gc::gc-read32 #x00005110)
        (sys.gc::gc-read32 #x0000510C)
        (sys.gc::gc-read32 #x00005114)
        (sys.gc::gc-read32 #x00005118)
        (sys.gc::gc-read32 #x0000511C)
        (sys.gc::gc-read32 #x00005120))
(format t "gx-f1: tfbl ~8,'0X pe-sr ~4,'0X->~4,'0X tok ~4,'0X pi ~4,'0X efb ~8,'0X xfb ~8,'0X xfb0-after ~8,'0X~%"
        (sys.gc::gc-read32 #x00005124)
        (sys.gc::gc-read32 #x00005128)
        (sys.gc::gc-read32 #x00005130)
        (sys.gc::gc-read32 #x0000512C)
        (sys.gc::gc-read32 #x00005134)
        (sys.gc::gc-read32 #x00005138)
        (sys.gc::gc-read32 #x0000513C)
        (sys.gc::gc-read32 #x00005140))
(format t "stm-sync: f0 ~8,'0X f1 ~8,'0X comb ~8,'0X ack ~8,'0X bway-ack ~8,'0X eq ~D~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030)
        (sys.gc::gc-read32 #x0000514C)
        (if (= (mem1-read32-le #x0000502C) (sys.gc::gc-read32 #x0000514C)) 1 0))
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
