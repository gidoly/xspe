;;;; wii_lle_live_dualcpu_gx_ddr_resets_batch221.lisp - Wii LLE Batch 221:
;;;; Live Dual-CPU Broadway PPC32 GX Rendering + Starlet ARM926EJ-S Hollywood
;;;; IPC / 93C56 SEEPROM / DDR-MEM2 / HW_RESETS / HW_CLOCKS / HW_PLLAI
;;;;   - Starlet enables CP15 MMU (VA 20004000h -> PA 10004000h) and enters WFI.
;;;;   - Broadway sends IPC Round 1 (cmd=1) to Starlet.
;;;;   - Starlet probes DDR/MEM2 controller (0D8B4220h, 0D8B4288h sticky bit 0,
;;;;     0D8B4200h), HW_RESETS (0D800194h), HW_CLOCKS (0D800190h), HW_PLLAI
;;;;     (0D8001D0h), HW_PLLAIEXT (0D8001CCh), reads 93C56 SEEPROM word 3 via
;;;;     HW_GPIO bit-bang (0D8000E0h..E8h), writes RGBA8 color descriptor
;;;;     2080E0FFh into shared MEM2, and replies via Hollywood IPC.
;;;;   - Broadway receives the IPC reply IRQ, feeds a live GX triangle draw
;;;;     using Starlet's color into the GX WGP FIFO (CC008000h), peeks the
;;;;     rendered EFB pixel at (5, 5) (C8005014h -> FF2080E0h), verifies all
;;;;     Starlet probe results, and stamps verify = 600D0221h.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

(defun mem2-read32-le (pa)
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet VA 20004000h, Broadway EA D0004000h):
;;;   +00h: cmd           (Broadway -> Starlet: 1)
;;;   +04h: status        (Starlet  -> Broadway: A5A50221h)
;;;   +08h: ddr_init_pre  (00000001h)
;;;   +0Ch: ddr_phy_pre   (00000001h)
;;;   +10h: ddr_init_post (000000A1h, bit 0 sticky)
;;;   +14h: ddr_phy_post  (00000055h, bit 0 sticky)
;;;   +18h: ddr_prot      (00001234h)
;;;   +1Ch: rst_pre       (FFFFFFFFh)
;;;   +20h: rst_post      (FFFFFFDFh)
;;;   +24h: clk_val       (00000043h)
;;;   +28h: pll_ai        (12345678h)
;;;   +2Ch: pll_ai_ext    (0000BEEFh)
;;;   +30h: seeprom_w3    (0000CAFEh)
;;;   +34h: gx_color      (2080E0FFh RGBA8)
;;;   +38h: done_r1       (Broadway IRQ handler sets 1)
;;;   +3Ch: verify_ok     (Broadway main writes BE 600D0221h on pass)
;;;   +40h: status_r1     (Broadway IRQ handler saves A5A50221h)
;;;   +44h: efb_px        (Broadway main writes BE FF2080E0h EFB peek at (5,5))
;;;   +48h: sctlr_saved   (Starlet SCTLR readback with M=1, V=1)
;;;   +4Ch: req_va_saved  (Starlet aliased VA: 20004000h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed 93C56 SEEPROM word 3 for Starlet GPIO bit-bang read.
(starlet-set-seeprom-word 3 #xCAFE)

;; Enable GX CP linked FIFO and PE alpha read mode 2; clear EFB [0..15]x[0..15].
(sys.gc::gc-write16 #x0C000002 #x0011)
(sys.gc::gc-write16 #x0C001008 #x0002)
(dotimes (y 16)
  (dotimes (x 16)
    (sys.gc::gc-write32 (+ #x08000000 (* y 4096) (* x 4)) #x00000000)
    (sys.gc::gc-write32 (+ #x08400000 (* y 4096) (* x 4)) #x00FFFFFF)))

;; Build ARMv5TEJ L1 section table in MEM1 at PA 00004000h (little-endian descriptors):
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)
(mem-write 32 #x00004340 #x0D000C02 :le) ; L1[0x0D0]: VA 0D000000h -> PA 0D000000h (Hollywood MMIO mirror)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO + DDR)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 virtual alias)

;; Clear Starlet pending IRQs before boot.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)

;; 1. Install Starlet ARM926EJ-S program in internal SRAM (FFFF0000h):
;; Vector table @ 000h
(starlet-sram-write32 #x000 #xEA00000E) ; Reset -> reset
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; IRQ -> irq_handler
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; Reset handler @ 040h
(starlet-sram-write32 #x040 #xE59F01B8) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x044 #xE59F21BC) ; R2 = L1 table PA (00004000h)
(starlet-sram-write32 #x048 #xEE022F10) ; MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x04C #xE3A02003) ; R2 = 3 (domain 0 manager)
(starlet-sram-write32 #x050 #xEE032F10) ; MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x054 #xEE112F10) ; MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x058 #xE3822001) ; SCTLR.M = 1
(starlet-sram-write32 #x05C #xEE012F10) ; MCR p15, 0, R2, c1, c0, 0 ; enable MMU
(starlet-sram-write32 #x060 #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x064 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x068 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x06C #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x070 #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x074 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x078 #xEE070F90) ; MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x07C #xEAFFFFFD) ; B wfi_loop
;; IRQ handler @ 080h
(starlet-sram-write32 #x080 #xE59FA178) ; R10 = HW_BASE (0D800000h)
(starlet-sram-write32 #x084 #xE59A8000) ; R8 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x088 #xE2889410) ; R9 = VA 20004000h (MMU alias of PA 10004000h)
(starlet-sram-write32 #x08C #xE589904C) ; save req_va_saved at +4Ch
(starlet-sram-write32 #x090 #xEE116F10) ; MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x094 #xE5896048) ; save sctlr_saved at +48h
(starlet-sram-write32 #x098 #xE59FB164) ; R11 = DDR_BASE (0D8B4000h)
(starlet-sram-write32 #x09C #xE59B2220) ; R2 = MEM_DDR_INIT pre (00000001h)
(starlet-sram-write32 #x0A0 #xE5892008) ; save ddr_init_pre at +08h
(starlet-sram-write32 #x0A4 #xE59B2288) ; R2 = DDR PHY status pre (00000001h)
(starlet-sram-write32 #x0A8 #xE589200C) ; save ddr_phy_pre at +0Ch
(starlet-sram-write32 #x0AC #xE3A020A0) ; R2 = A0h
(starlet-sram-write32 #x0B0 #xE58B2220) ; write MEM_DDR_INIT = A0h (bit 0 sticky)
(starlet-sram-write32 #x0B4 #xE59B2220) ; readback MEM_DDR_INIT -> A1h
(starlet-sram-write32 #x0B8 #xE5892010) ; save ddr_init_post at +10h
(starlet-sram-write32 #x0BC #xE3A02054) ; R2 = 54h
(starlet-sram-write32 #x0C0 #xE58B2288) ; write DDR PHY = 54h (bit 0 sticky)
(starlet-sram-write32 #x0C4 #xE59B2288) ; readback DDR PHY -> 55h
(starlet-sram-write32 #x0C8 #xE5892014) ; save ddr_phy_post at +14h
(starlet-sram-write32 #x0CC #xE3A02C12) ; R2 = 1200h
(starlet-sram-write32 #x0D0 #xE3822034) ; R2 = 1234h
(starlet-sram-write32 #x0D4 #xE58B2200) ; write 0D8B4200h = 1234h
(starlet-sram-write32 #x0D8 #xE59B2200) ; readback 0D8B4200h -> 1234h
(starlet-sram-write32 #x0DC #xE5892018) ; save ddr_prot at +18h
(starlet-sram-write32 #x0E0 #xE59A2194) ; R2 = HW_RESETS initial (FFFFFFFFh)
(starlet-sram-write32 #x0E4 #xE589201C) ; save rst_pre at +1Ch
(starlet-sram-write32 #x0E8 #xE59F211C) ; R2 = FFFFFFDFh
(starlet-sram-write32 #x0EC #xE58A2194) ; write HW_RESETS = FFFFFFDFh
(starlet-sram-write32 #x0F0 #xE59A2194) ; readback HW_RESETS
(starlet-sram-write32 #x0F4 #xE5892020) ; save rst_post at +20h
(starlet-sram-write32 #x0F8 #xE3A02043) ; R2 = 43h
(starlet-sram-write32 #x0FC #xE58A2190) ; write HW_CLOCKS = 43h
(starlet-sram-write32 #x100 #xE59A2190) ; readback HW_CLOCKS
(starlet-sram-write32 #x104 #xE5892024) ; save clk_val at +24h
(starlet-sram-write32 #x108 #xE59F2100) ; R2 = 12345678h
(starlet-sram-write32 #x10C #xE58A21D0) ; write HW_PLLAI = 12345678h
(starlet-sram-write32 #x110 #xE59A21D0) ; readback HW_PLLAI
(starlet-sram-write32 #x114 #xE5892028) ; save pll_ai at +28h
(starlet-sram-write32 #x118 #xE59F20F4) ; R2 = 0000BEEFh
(starlet-sram-write32 #x11C #xE58A21CC) ; write HW_PLLAIEXT = 0000BEEFh
(starlet-sram-write32 #x120 #xE59A21CC) ; readback HW_PLLAIEXT
(starlet-sram-write32 #x124 #xE589202C) ; save pll_ai_ext at +2Ch
(starlet-sram-write32 #x128 #xE3A00C1C) ; R0 = 1C00h (CS|CLK|MOSI outputs)
(starlet-sram-write32 #x12C #xE58A00E4) ; HW_GPIO_DIR = 1C00h
(starlet-sram-write32 #x130 #xE3A04003) ; R4 = SEEPROM word 3
(starlet-sram-write32 #x134 #xEA000011) ; B seeprom_read (preserves LR_irq!) -> R5 = CAFEh
(starlet-sram-write32 #x138 #xE5895030) ; save seeprom_w3 at +30h
(starlet-sram-write32 #x13C #xE59F20D4) ; R2 = 2080E0FFh (RGBA8)
(starlet-sram-write32 #x140 #xE5892034) ; save gx_color at +34h
(starlet-sram-write32 #x144 #xE59F20D0) ; R2 = A5A50221h
(starlet-sram-write32 #x148 #xE5892004) ; write status at +04h
(starlet-sram-write32 #x14C #xE58A8008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x150 #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x154 #xE58A400C) ; HW_IPC_ARMCTRL = IY1|Y1|X1
(starlet-sram-write32 #x158 #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x15C #xE58A4038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x160 #xE25EF004) ; SUBS PC, LR, #4
;; Subroutine seeprom_read @ 180h (R4 = addr -> R5 = 16-bit word, R10 = HW_BASE)
(starlet-sram-write32 #x180 #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x184 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x188 #xE3842C03) ; ORR R2, R4, #0x300 (READ)
(starlet-sram-write32 #x18C #xE3A0300A) ; MOV R3, #10
(starlet-sram-write32 #x190 #xE3A01C04) ; MOV R1, #0x400 (CS=1)
(starlet-sram-write32 #x194 #xE3120C02) ; TST R2, #0x200
(starlet-sram-write32 #x198 #x13811C10) ; ORRNE R1, R1, #0x1000
(starlet-sram-write32 #x19C #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1A0 #xE3811C08) ; ORR R1, R1, #0x800
(starlet-sram-write32 #x1A4 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1A8 #xE3C11C08) ; BIC R1, R1, #0x800
(starlet-sram-write32 #x1AC #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1B0 #xE1A02082) ; LSL R2, R2, #1
(starlet-sram-write32 #x1B4 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x1B8 #x1AFFFFF4) ; BNE rd_cmd
(starlet-sram-write32 #x1BC #xE3A05000) ; MOV R5, #0
(starlet-sram-write32 #x1C0 #xE3A03010) ; MOV R3, #16
(starlet-sram-write32 #x1C4 #xE3A01C0C) ; MOV R1, #0xC00 (CS=1, CLK=1)
(starlet-sram-write32 #x1C8 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1CC #xE59A60E8) ; LDR R6, [R10, #0xE8] (HW_GPIO_IN)
(starlet-sram-write32 #x1D0 #xE1A05085) ; LSL R5, R5, #1
(starlet-sram-write32 #x1D4 #xE3160C20) ; TST R6, #0x2000 (MISO)
(starlet-sram-write32 #x1D8 #x13855001) ; ORRNE R5, R5, #1
(starlet-sram-write32 #x1DC #xE3A01C04) ; MOV R1, #0x400 (CS=1, CLK=0)
(starlet-sram-write32 #x1E0 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1E4 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x1E8 #x1AFFFFF5) ; BNE rd_data
(starlet-sram-write32 #x1EC #xE3A01000) ; MOV R1, #0 (CS=0)
(starlet-sram-write32 #x1F0 #xE58A10E0) ; STR R1, [R10, #0xE0]
(starlet-sram-write32 #x1F4 #xEAFFFFCF) ; B 138h (return to IRQ handler preserving LR_irq)
;; Literal pool @ 200h
(starlet-sram-write32 #x200 #x0D800000) ; hw_base
(starlet-sram-write32 #x204 #x0D8B4000) ; ddr_base
(starlet-sram-write32 #x208 #x00004000) ; l1_pa
(starlet-sram-write32 #x20C #xFFFFFFBF) ; rst_val (bit 6, preserving bit 5 RSTB_CPU)
(starlet-sram-write32 #x210 #x12345678) ; pll_ai_val
(starlet-sram-write32 #x214 #x0000BEEF) ; pll_ext_val
(starlet-sram-write32 #x218 #x2080E0FF) ; gx_color (RGBA8)
(starlet-sram-write32 #x21C #xA5A50221) ; status_r1

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 4)
    (lwbrx 12 11 8)                      ; status (LE->BE) = A5A50221h
    (li 8 #x40) (stwbrx 12 11 8)         ; status_r1 = A5A50221h
    (li 9 1)
    (li 8 #x38) (stwbrx 9 11 8)          ; done_r1 = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00004000h (EA 80004000h):
(let ((prog
       (append
        '((lis 3 #xCC00) (ori 3 3 #x3000)
          (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
          (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
          (lis 3 #xCD00)
          (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
          (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
          (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = REQ_EA (D0004000h)
          (li 6 0)
          (li 8 #x38) (stwbrx 6 5 8)          ; done_r1 = 0
          (stw 6 #x3C 5)                      ; verify_ok = 0
          (stw 6 #x44 5)                      ; efb_px = 0
          ;; Send IPC command 1 to Starlet
          (li 6 1) (li 8 0) (stwbrx 6 5 8)
          (lis 6 #x1000) (ori 6 6 #x4000)
          (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
          (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
          wait_r1
          (li 8 #x38) (lwbrx 7 5 8)
          (cmpwi 7 0)
          (beq wait_r1)
          ;; Load Starlet's RGBA8 color from MEM2 (+34h) into r20
          (li 8 #x34) (lwbrx 20 5 8)
          ;; Set up GX WGP base in r18 (CC008000h)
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
        ;; Draw 0x90 TRIANGLES count=3: (0,0)-(15,0)-(0,15) at z=100 using Starlet color r20
        '((li 4 #x90) (stb 4 0 18)
          (li 4 3) (sth 4 0 18))
        (gx-vtx-r20-insns 0 0 100)
        (gx-vtx-r20-insns 15 0 100)
        (gx-vtx-r20-insns 0 15 100)
        ;; Peek EFB color pixel (5, 5) at C8005014h and store to +44h (BE)
        '((lis 22 #xC800)
          (lwz 21 #x5014 22)
          (stw 21 #x44 5)
          ;; Verify rendered EFB pixel == FF2080E0h (ARGB from Starlet RGBA8 2080E0FFh)
          (lis 9 #xFF20) (ori 9 9 #x80E0)
          (cmpw 21 9) (bne fail)
          ;; Verify Starlet DDR/MEM2, HW_RESETS, HW_CLOCKS, PLL, SEEPROM, MMU VA probes
          (li 8 #x10) (lwbrx 7 5 8)
          (cmpwi 7 #xA1) (bne fail)           ; ddr_init_post
          (li 8 #x14) (lwbrx 7 5 8)
          (cmpwi 7 #x55) (bne fail)           ; ddr_phy_post
          (li 8 #x18) (lwbrx 7 5 8)
          (cmpwi 7 #x1234) (bne fail)         ; ddr_prot
          (li 8 #x1C) (lwbrx 7 5 8)
          (cmpwi 7 -1) (bne fail)             ; rst_pre == FFFFFFFFh
          (li 8 #x20) (lwbrx 7 5 8)
          (lis 9 #xFFFF) (ori 9 9 #xFFBF)
          (cmpw 7 9) (bne fail)               ; rst_post == FFFFFFBFh
          (li 8 #x24) (lwbrx 7 5 8)
          (cmpwi 7 #x43) (bne fail)           ; clk_val == 43h
          (li 8 #x28) (lwbrx 7 5 8)
          (lis 9 #x1234) (ori 9 9 #x5678)
          (cmpw 7 9) (bne fail)               ; pll_ai == 12345678h
          (li 8 #x2C) (lwbrx 7 5 8)
          (li 9 #x0000) (ori 9 9 #xBEEF)
          (cmpw 7 9) (bne fail)               ; pll_ai_ext == 0000BEEFh
          (li 8 #x30) (lwbrx 7 5 8)
          (li 9 #x0000) (ori 9 9 #xCAFE)
          (cmpw 7 9) (bne fail)               ; seeprom_w3 == 0000CAFEh
          (li 8 #x4C) (lwbrx 7 5 8)
          (lis 9 #x2000) (ori 9 9 #x4000)
          (cmpw 7 9) (bne fail)               ; req_va_saved == 20004000h
          (lis 9 #x600D) (ori 9 9 #x0221)
          (stw 9 #x3C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0221)
          (stw 9 #x3C 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway at 80010000h (away from Starlet L1 table at 00004000h..00007FFFh).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step 64)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution across IPC + GX triangle draw.
  (starlet-step-dual 2048 4)
  (let ((sctlr (mem2-read32-le #x10004048)))
    (format t "ddr: init-pre ~8,'0X phy-pre ~8,'0X init-post ~8,'0X phy-post ~8,'0X prot ~8,'0X~%"
            (mem2-read32-le #x10004008)
            (mem2-read32-le #x1000400C)
            (mem2-read32-le #x10004010)
            (mem2-read32-le #x10004014)
            (mem2-read32-le #x10004018))
    (format t "clks-rst: rst-pre ~8,'0X rst-post ~8,'0X clk ~8,'0X pll-ai ~8,'0X pll-ext ~8,'0X~%"
            (mem2-read32-le #x1000401C)
            (mem2-read32-le #x10004020)
            (mem2-read32-le #x10004024)
            (mem2-read32-le #x10004028)
            (mem2-read32-le #x1000402C))
    (format t "seeprom-gx: w3 ~8,'0X color ~8,'0X efb ~8,'0X~%"
            (mem2-read32-le #x10004030)
            (mem2-read32-le #x10004034)
            (sys.gc::gc-read32 #x10004044))
    (format t "dual-ipc: halted-pre ~D r1 ~8,'0X done1 ~D verify ~8,'0X~%"
            halted-pre
            (mem2-read32-le #x10004040)
            (mem2-read32-le #x10004038)
            (sys.gc::gc-read32 #x1000403C))
    (format t "mmu-irqs: va ~8,'0X sctlr-m ~D sctlr-v ~D faults-mmu ~D armirq ~8,'0X ppcirq ~8,'0X~%"
            (mem2-read32-le #x1000404C)
            (logand sctlr 1)
            (logand (ash sctlr -13) 1)
            *starlet-mmu-faults*
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
