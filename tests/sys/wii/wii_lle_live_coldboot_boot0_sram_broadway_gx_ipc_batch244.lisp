;;;; wii_lle_live_coldboot_boot0_sram_broadway_gx_ipc_batch244.lisp - Wii LLE Batch 244:
;;;; Live Dual-CPU Cold-Boot from Boot0 ROM (FFFF0000h) -> Stage-1 SRAM (0D400200h) ->
;;;; Broadway PPC32 Wakeup, VI + GX Triangle + EFB->XFB (MEM1 00100000h) + Hollywood IPC:
;;;;   1. Starts with HW_BOOT0 = 0 (Boot0 ROM overlay active at FFFF0000h), HW_AHBPROT = 0
;;;;      (locked), and Broadway held in hardware reset (HW_RESETS = FFFFFFDFh, SRSTB_CPU=0).
;;;;   2. Live Starlet ARM926EJ-S cold-boots from Boot0 ROM at FFFF0000h:
;;;;        - Writes boot_seed (B0070244h) and stage1_marker (53544731h 'STG1') into MEM1
;;;;          at PA 00005000h..00005004h.
;;;;        - Jumps (BX R4) into Stage-1 SRAM at 0D400200h.
;;;;   3. Live Stage-1 SRAM (0D400200h):
;;;;        - Verifies stage1_marker == 53544731h -> saves stage1_ok = 1 at PA 00005008h.
;;;;        - Disables Boot0 ROM (HW_BOOT0 = 00001000h at 0D80018Ch).
;;;;        - Reads FFFF0018h to verify it now aliases the SRAM IRQ vector (EA000018h).
;;;;        - Reads HW_AHBPROT pre (0), unlocks HW_AHBPROT = FFFFFFFFh, saves post.
;;;;        - Enables IPC IRQ + CPSR IRQ, releases Broadway via HW_RESETS.RSTB_CPU
;;;;          (0D800194h |= 20h -> FFFFFFFFh), and enters WFI.
;;;;   4. Live Broadway PPC32 wakes at PA 00010000h (EA 80010000h):
;;;;        - Configures VI (TFBL = 00100000h, DCR = 0005h).
;;;;        - Draws a GX triangle through WGP (CC008000h) and copies EFB->XFB into 00100000h.
;;;;        - Exchanges Hollywood IPC ping/ACK (A5A50244h) with Starlet's straight-line
;;;;          SRAM IRQ handler (no BL).
;;;;        - Reloads base regs after 0x500, verifies boot_seed (B0070244h), stage1_ok (1),
;;;;          HW_BOOT0 == 1000h, FFFF0018h == EA000018h, HW_AHBPROT (0 -> FFFFFFFFh),
;;;;          HW_RESETS == FFFFFFFFh, non-zero XFB pixel (6FB86F4Fh), EFB pixel (FF2080E0h),
;;;;          and IPC ACK (A5A50244h) on-CPU, then stamps verify = 600D0244h.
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

;;; Shared MEM1 boot/handoff block (PA 00005000h, Broadway EA 80005000h):
;;;   +00h: boot_seed     (Boot0   -> Broadway: B0070244h LE)
;;;   +04h: stage1_marker (Boot0   -> Stage-1:  53544731h 'STG1' LE)
;;;   +08h: stage1_ok     (Stage-1 -> Broadway: 00000001h LE)
;;;   +0Ch: boot0_post    (Stage-1 -> Broadway: 00001000h LE)
;;;   +10h: vec_irq_post  (Stage-1 -> Broadway: EA000018h LE)
;;;   +14h: ahbprot_pre   (Stage-1 -> Broadway: 00000000h LE)
;;;   +18h: ahbprot_post  (Stage-1 -> Broadway: FFFFFFFFh LE)
;;;   +1Ch: rst_post      (Stage-1 -> Broadway: FFFFFFFFh LE)
;;;
;;; Shared MEM1 IPC mailbox (PA 00004000h, Broadway EA 80004000h):
;;;   +00h: ack_status    (Starlet  -> Broadway: A5A50244h LE)
;;;   +04h: ipc_done      (Broadway IRQ handler sets 1 LE)
;;;   +08h: status_irq    (Broadway IRQ handler copies A5A50244h LE)
;;;   +0Ch: verify        (Broadway main writes BE 600D0244h pass / DEAD0244h fail)
;;;
;;; GX / VI readback buffer (PA 00005100h, Broadway EA 80005100h):
;;;   +00h: vi_tfbl       (00100000h BE)
;;;   +04h: vi_dcr        (00000005h BE)
;;;   +08h: efb_px        (FF2080E0h BE)
;;;   +0Ch: xfb_px        (6FB86F4Fh BE)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Clear shared MEM1 boot block, IPC mailbox, GX/VI readback buffer, and XFB target.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00005100 (ash i 2)) 0))
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00100000 (ash i 2)) 0))

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Boot0 ROM image at FFFF0000h (active while HW_BOOT0 bit 12 == 0).
(starlet-boot0-write32 #x000 #xEA00000E) ; 000: Reset -> boot0_start (040h)
(starlet-boot0-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-boot0-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-boot0-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-boot0-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-boot0-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-boot0-write32 #x018 #xEAFFFFFE) ; 018: IRQ -> B . (replaced by SRAM after disable)
(starlet-boot0-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .
;; boot0_start @ 040h
(starlet-boot0-write32 #x040 #xE59F0018) ; 040: LDR R0, =MEM1_BOOT (060h)
(starlet-boot0-write32 #x044 #xE59F1018) ; 044: LDR R1, =boot_seed (064h)
(starlet-boot0-write32 #x048 #xE5801000) ; 048: STR R1, [R0, #0x00] ; boot_seed = B0070244h
(starlet-boot0-write32 #x04C #xE59F2014) ; 04C: LDR R2, =stage1_marker (068h)
(starlet-boot0-write32 #x050 #xE5802004) ; 050: STR R2, [R0, #0x04] ; stage1_marker = 'STG1'
(starlet-boot0-write32 #x054 #xE59F4010) ; 054: LDR R4, =stage1_entry (06Ch)
(starlet-boot0-write32 #x058 #xE12FFF14) ; 058: BX R4
;; Boot0 literal pool @ 060h
(starlet-boot0-write32 #x060 #x00005000) ; 060: mem1_boot
(starlet-boot0-write32 #x064 #xB0070244) ; 064: boot_seed
(starlet-boot0-write32 #x068 #x53544731) ; 068: stage1_marker ('STG1')
(starlet-boot0-write32 #x06C #x0D400200) ; 06C: stage1_entry

;; 2. Install Stage-1 SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..0B0h),
;;    and Stage-1 code (200h..29Ch). Once HW_BOOT0 bit 12 is set, FFFF0000h aliases these.
(starlet-sram-write32 #x000 #xEAFFFFFE) ; 000: Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; Straight-line IPC IRQ handler (080h): NO BL so LR_irq is never clobbered.
(starlet-sram-write32 #x080 #xE59FA024) ; 080: LDR R10, =0D800000h (0ACh)
(starlet-sram-write32 #x084 #xE59A8000) ; 084: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x088 #xE59F2020) ; 088: LDR R2, =A5A50244h (0B0h)
(starlet-sram-write32 #x08C #xE5882000) ; 08C: STR R2, [R8, #0x00] ; ack_status
(starlet-sram-write32 #x090 #xE58A8008) ; 090: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x094 #xE3A04015) ; 094: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x098 #xE58A400C) ; 098: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x09C #xE3A04101) ; 09C: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0A0 #xE58A4038) ; 0A0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0A4 #xE25EF004) ; 0A4: SUBS PC, LR, #4
(starlet-sram-write32 #x0A8 #xE1A00000) ; 0A8: NOP
(starlet-sram-write32 #x0AC #x0D800000) ; 0AC: LIT hw_base
(starlet-sram-write32 #x0B0 #xA5A50244) ; 0B0: LIT ack_status

;; Stage-1 SRAM entry @ 200h (physical 0D400200h)
(starlet-sram-write32 #x200 #xE59F0088) ; 200: LDR R0, =0D800000h (290h)
(starlet-sram-write32 #x204 #xE59F1088) ; 204: LDR R1, =00005000h (294h)
(starlet-sram-write32 #x208 #xE5912004) ; 208: LDR R2, [R1, #0x04] ; stage1_marker
(starlet-sram-write32 #x20C #xE59F3084) ; 20C: LDR R3, =53544731h (298h)
(starlet-sram-write32 #x210 #xE1520003) ; 210: CMP R2, R3
(starlet-sram-write32 #x214 #xE3A02000) ; 214: MOV R2, #0
(starlet-sram-write32 #x218 #x03A02001) ; 218: MOVEQ R2, #1
(starlet-sram-write32 #x21C #xE5812008) ; 21C: STR R2, [R1, #0x08] ; save stage1_ok
(starlet-sram-write32 #x220 #xE3A02A01) ; 220: MOV R2, #0x1000
(starlet-sram-write32 #x224 #xE580218C) ; 224: STR R2, [R0, #0x18C] ; HW_BOOT0 = 1000h
(starlet-sram-write32 #x228 #xE590318C) ; 228: LDR R3, [R0, #0x18C] ; readback HW_BOOT0
(starlet-sram-write32 #x22C #xE581300C) ; 22C: STR R3, [R1, #0x0C] ; save boot0_post
(starlet-sram-write32 #x230 #xE59F4064) ; 230: LDR R4, =FFFF0018h (29Ch)
(starlet-sram-write32 #x234 #xE5943000) ; 234: LDR R3, [R4, #0x00] ; now SRAM EA000018h
(starlet-sram-write32 #x238 #xE5813010) ; 238: STR R3, [R1, #0x10] ; save vec_irq_post
(starlet-sram-write32 #x23C #xE5903064) ; 23C: LDR R3, [R0, #0x64] ; HW_AHBPROT pre (0)
(starlet-sram-write32 #x240 #xE5813014) ; 240: STR R3, [R1, #0x14] ; save ahbprot_pre
(starlet-sram-write32 #x244 #xE3E02000) ; 244: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x248 #xE5802064) ; 248: STR R2, [R0, #0x64] ; unlock HW_AHBPROT
(starlet-sram-write32 #x24C #xE5903064) ; 24C: LDR R3, [R0, #0x64] ; readback FFFFFFFFh
(starlet-sram-write32 #x250 #xE5813018) ; 250: STR R3, [R1, #0x18] ; save ahbprot_post
(starlet-sram-write32 #x254 #xE3A02010) ; 254: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x258 #xE580200C) ; 258: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x25C #xE3A02101) ; 25C: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x260 #xE580203C) ; 260: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x264 #xE321F053) ; 264: MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x268 #xE5902194) ; 268: LDR R2, [R0, #0x194] ; HW_RESETS (FFFFFFDFh)
(starlet-sram-write32 #x26C #xE3822020) ; 26C: ORR R2, R2, #0x20 ; set SRSTB_CPU = 1
(starlet-sram-write32 #x270 #xE5802194) ; 270: STR R2, [R0, #0x194] ; release Broadway
(starlet-sram-write32 #x274 #xE581201C) ; 274: STR R2, [R1, #0x1C] ; save rst_post
(starlet-sram-write32 #x278 #xE3A02000) ; 278: MOV R2, #0
(starlet-sram-write32 #x27C #xEE070F90) ; 27C: WFI
(starlet-sram-write32 #x280 #xEAFFFFFD) ; 280: B wfi_loop (27Ch)
;; Stage-1 literal pool @ 290h
(starlet-sram-write32 #x290 #x0D800000) ; 290: hw_base
(starlet-sram-write32 #x294 #x00005000) ; 294: mem1_boot
(starlet-sram-write32 #x298 #x53544731) ; 298: stage1_marker ('STG1')
(starlet-sram-write32 #x29C #xFFFF0018) ; 29C: high_irq_vec

;; 3. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x00)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50244h
    (li 8 #x08) (stwbrx 12 11 8)         ; status_irq = A5A50244h
    (li 9 1)
    (li 8 #x04) (stwbrx 9 11 8)          ; ipc_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 4. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       (append
        '(;; Enable MSR.EE (0x8000)
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4)
          ;; r11 = GX/VI readback buffer EA (80005100h)
          (lis 11 #x8000) (ori 11 11 #x5100)
          ;; --- VI configuration (CC002000h) ---
          (lis 22 #xCC00) (ori 22 22 #x2000)
          (li 4 #x0005) (sth 4 #x02 22)    ; VI_DCR = ENB | NIN
          (lis 4 #x0010) (stw 4 #x1C 22)   ; VI_TFBL = 00100000h
          (lwz 7 #x1C 22) (stw 7 #x00 11)  ; [5100h] = VI_TFBL
          (lhz 7 #x02 22) (stw 7 #x04 11)  ; [5104h] = VI_DCR
          ;; --- Clear PI_INTSR ---
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)
          ;; --- Load vertex color RGBA8 = 2080E0FFh into r20; WGP base in r18 ---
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
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00100000h (00100000h >> 5 = 008000h)
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x008000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        '(;; Peek EFB color pixel (5, 5) at C8005014h and read XFB YUYV pair at EA 80100000h
          (lis 22 #xC800)
          (lwz 21 #x5014 22) (stw 21 #x08 11) ; [5108h] = FF2080E0h
          (lis 22 #x8010)
          (lwz 23 0 22) (stw 23 #x0C 11)      ; [510Ch] = 6FB86F4Fh
          ;; --- Set up PI & Hollywood IPC interrupts ---
          (lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
          (lis 5 #x8000) (ori 5 5 #x4000)     ; r5 = IPC mailbox EA (80004000h)
          ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
          (lis 6 #x0000) (ori 6 6 #x4000)
          (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00004000h
          (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
          wait_ipc
          (li 8 #x04) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_ipc)
          ;; Reload base regs (r5, r11, r12, r14) after 0x500 IRQ handler clobbered r8..r12
          (lis 5 #x8000) (ori 5 5 #x4000)     ; IPC mailbox EA
          (lis 11 #x8000) (ori 11 11 #x5100)  ; GX/VI readback buffer EA
          (lis 12 #x8010)                     ; XFB EA (80100000h)
          (lis 14 #x8000) (ori 14 14 #x5000)  ; Boot/handoff block EA
          ;; Verify Boot0 seed, Stage-1 marker check, HW_BOOT0 == 1000h, FFFF0018h alias,
          ;; HW_AHBPROT transition (0 -> FFFFFFFFh), HW_RESETS == FFFFFFFFh
          (li 8 #x00) (lwbrx 7 14 8)
          (lis 9 #xB007) (ori 9 9 #x0244)
          (cmpw 7 9) (bne fail)               ; boot_seed == B0070244h
          (li 8 #x08) (lwbrx 7 14 8)
          (cmpwi 7 1) (bne fail)              ; stage1_ok == 1
          (li 8 #x0C) (lwbrx 7 14 8)
          (cmpwi 7 #x1000) (bne fail)        ; boot0_post == 00001000h
          (li 8 #x10) (lwbrx 7 14 8)
          (lis 9 #xEA00) (ori 9 9 #x0018)
          (cmpw 7 9) (bne fail)               ; vec_irq_post == EA000018h
          (li 8 #x14) (lwbrx 7 14 8)
          (cmpwi 7 0) (bne fail)              ; ahbprot_pre == 00000000h
          (li 8 #x18) (lwbrx 7 14 8)
          (cmpwi 7 -1) (bne fail)             ; ahbprot_post == FFFFFFFFh
          (li 8 #x1C) (lwbrx 7 14 8)
          (cmpwi 7 -1) (bne fail)             ; rst_post == FFFFFFFFh
          ;; Verify VI_TFBL, VI_DCR, EFB pixel, non-zero XFB pixel (saved + live)
          (lwz 7 #x00 11) (lis 9 #x0010) (cmpw 7 9) (bne fail)
          (lwz 7 #x04 11) (cmpwi 7 #x0005) (bne fail)
          (lwz 7 #x08 11) (lis 9 #xFF20) (ori 9 9 #x80E0) (cmpw 7 9) (bne fail)
          (lwz 7 #x0C 11) (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          (lwz 7 0 12) (cmpwi 7 0) (beq fail)
          (lis 9 #x6FB8) (ori 9 9 #x6F4F) (cmpw 7 9) (bne fail)
          ;; Verify IPC ACK status
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #xA5A5) (ori 9 9 #x0244)
          (cmpw 7 9) (bne fail)
          (lis 9 #x600D) (ori 9 9 #x0244)
          (stw 9 #x0C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0244)
          (stw 9 #x0C 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 5. Start Broadway PC at 80010000h while held in reset with Boot0 ROM active at FFFF0000h.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(let ((boot0-pre (sys.gc::hw-read32 #x18C))
      (boot0-act-pre (starlet-boot0-active-p))
      (boot0-w0 (arm-bus-read32 #xFFFF0000))
      (rst-pre (sys.gc::hw-read32 #x194))
      (held-pre (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
  ;; Run 16 dual-CPU steps with arm_per_ppc=0: Broadway must stay frozen at 80010000h.
  (starlet-step-dual 16 0)
  (let ((pc-held (sys.gc::ppu-pc sys.gc::*cpu*))
        (was-reset *starlet-ppc-was-reset*))
    ;; Run live dual-CPU execution: Boot0 -> Stage-1 SRAM -> Broadway VI/GX/XFB -> IPC.
    (starlet-step-dual 8192 4)
    (format t "boot0-pre: reg ~8,'0X active ~D w0 ~8,'0X~%"
            boot0-pre boot0-act-pre boot0-w0)
    (format t "cold-reset: pre ~8,'0X held ~D pc-held ~8,'0X was-reset ~D post ~8,'0X~%"
            rst-pre held-pre pc-held was-reset (mem1-read32-le #x0000501C))
    (format t "handoff: seed ~8,'0X marker ~8,'0X ok ~D boot0 ~8,'0X active ~D vec18 ~8,'0X~%"
            (mem1-read32-le #x00005000)
            (mem1-read32-le #x00005004)
            (mem1-read32-le #x00005008)
            (mem1-read32-le #x0000500C)
            (starlet-boot0-active-p)
            (mem1-read32-le #x00005010))
    (format t "ahbprot: pre ~8,'0X post ~8,'0X~%"
            (mem1-read32-le #x00005014)
            (mem1-read32-le #x00005018))
    (format t "gx-vi-xfb: tfbl ~8,'0X dcr ~8,'0X xfb-addr ~8,'0X efb ~8,'0X xfb ~8,'0X~%"
            (sys.gc::gc-read32 #x00005100)
            (sys.gc::gc-read32 #x00005104)
            (sys.gc::vi-xfb-address 0)
            (sys.gc::gc-read32 #x00005108)
            (sys.gc::gc-read32 #x0000510C))
    (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem1-read32-le #x00004000)
            (mem1-read32-le #x00004008)
            (mem1-read32-le #x00004004)
            (sys.gc::gc-read32 #x0000400C)
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
