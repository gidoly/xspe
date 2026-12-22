;;;; wii_lle_live_dualcpu_gx_xfb_sdio1_ohci1_batch222.lisp - Wii LLE Batch 222:
;;;; Live Dual-CPU Broadway PPC32 GX + EFB-to-XFB Copy + VI + Starlet ARM926EJ-S
;;;; Hollywood SDHC1 (Wi-Fi SDIO) / OHCI1 (Bluetooth) / 2-Part Chained AES-128-CBC
;;;;   - Starlet enables CP15 MMU (VA 20004000h -> PA 10004000h) and enters WFI.
;;;;   - Broadway sends IPC Round 1 (cmd=1) to Starlet.
;;;;   - Starlet probes SDHC1 (0D080000h: CAPS, CMD8 SEND_IF_COND echo, INT_STATUS),
;;;;     OHCI1 (0D060000h: HcRevision, HcRhDescriptorA, HcControl), runs a 2-part
;;;;     chained AES-128-CBC encrypt (CHAIN_IV=1) comparing against a single-shot
;;;;     2-block encrypt plus a 2-part chained decrypt round-trip (0D020000h),
;;;;     writes RGBA8 color descriptor 2080E0FFh into shared MEM2, and replies via
;;;;     Hollywood IPC.
;;;;   - Broadway receives the IPC reply IRQ, draws a GX triangle using Starlet's
;;;;     color, peeks EFB (5, 5) -> FF2080E0h, sets VI_TFBL (CC00201Ch -> 00020000h),
;;;;     executes an EFB-to-XFB copy (BP 52h = 004003h) into MEM1 XFB (00020000h),
;;;;     verifies the YUYV XFB pixel word (6FB86F4Fh) and all Starlet probe results,
;;;;     and stamps verify = 600D0222h.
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
;;;   +04h: status        (Starlet  -> Broadway: A5A50222h)
;;;   +08h: sdhc1_caps    (010032B2h)
;;;   +0Ch: sdhc1_resp0   (000001AAh)
;;;   +10h: sdhc1_intsts  (00000001h, COMMAND_COMPLETE latched before W1C)
;;;   +14h: ohci1_rev     (00000010h)
;;;   +18h: ohci1_rhdesca (00000002h)
;;;   +1Ch: ohci1_ctrl    (00000080h)
;;;   +20h: aes_chain_ok  (1: chained 1+1 encrypt matches 2-block single-shot)
;;;   +24h: aes_dec_ok    (1: chained 1+1 decrypt recovers original 32-byte plaintext)
;;;   +34h: gx_color      (2080E0FFh RGBA8)
;;;   +38h: done_r1       (Broadway IRQ handler sets 1)
;;;   +3Ch: verify_ok     (Broadway main writes BE 600D0222h on pass)
;;;   +40h: status_r1     (Broadway IRQ handler saves A5A50222h)
;;;   +44h: efb_px        (Broadway main writes BE FF2080E0h EFB peek at (5,5))
;;;   +48h: xfb_px        (Broadway main writes BE 6FB86F4Fh XFB word at 00020000h)
;;;   +4Ch: req_va_saved  (Starlet aliased VA: 20004000h)
;;;   +50h: sctlr_saved   (Starlet SCTLR readback with M=1, V=1)
;;;
;;; AES DMA buffers in MEM2:
;;;   10004100h..11Fh: 32-byte plaintext input
;;;   10004200h..21Fh: 32-byte single-shot 2-block ciphertext
;;;   10004220h..23Fh: 32-byte chained 1+1-block ciphertext
;;;   10004240h..25Fh: 32-byte chained 1+1-block decrypted output

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed 32-byte AES plaintext at PA 10004100h and zero ciphertext/output buffers.
(dotimes (i 32)
  (sys.gc::gc-write8 (+ #x10004100 i) (logand (+ #x40 i) #xFF))
  (sys.gc::gc-write8 (+ #x10004200 i) 0)
  (sys.gc::gc-write8 (+ #x10004220 i) 0)
  (sys.gc::gc-write8 (+ #x10004240 i) 0))

;; Clear MEM1 XFB target word at PA 00020000h.
(sys.gc::gc-write32 #x00020000 0)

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
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO)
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
(starlet-sram-write32 #x018 #xEA000018) ; IRQ -> irq
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; Reset handler @ 040h
(starlet-sram-write32 #x040 #xE59F01B8) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x044 #xE59F21C4) ; R2 = L1 table PA (00004000h)
(starlet-sram-write32 #x048 #xEE022F10) ; TTBR0 = R2
(starlet-sram-write32 #x04C #xE3A02003) ; R2 = 3 (domain 0 manager)
(starlet-sram-write32 #x050 #xEE032F10) ; DACR = R2
(starlet-sram-write32 #x054 #xEE112F10) ; read SCTLR
(starlet-sram-write32 #x058 #xE3822001) ; SCTLR.M = 1
(starlet-sram-write32 #x05C #xEE012F10) ; write SCTLR
(starlet-sram-write32 #x060 #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x064 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x068 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x06C #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x070 #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x074 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x078 #xEE070F90) ; WFI
(starlet-sram-write32 #x07C #xEAFFFFFD) ; B wfi_loop
;; IRQ handler @ 080h
(starlet-sram-write32 #x080 #xE59FA178) ; R10 = HW_BASE (0D800000h)
(starlet-sram-write32 #x084 #xE59A8000) ; R8 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x088 #xE2889410) ; R9 = VA 20004000h (MMU alias)
(starlet-sram-write32 #x08C #xE589904C) ; save req_va_saved at +4Ch
(starlet-sram-write32 #x090 #xEE116F10) ; MRC SCTLR -> R6
(starlet-sram-write32 #x094 #xE5896050) ; save sctlr_saved at +50h
;; SDHC1 (0D080000h)
(starlet-sram-write32 #x098 #xE59FB164) ; R11 = SDHC1 (0D080000h)
(starlet-sram-write32 #x09C #xE59B2040) ; R2 = SDHC1_CAPS
(starlet-sram-write32 #x0A0 #xE5892008) ; save sdhc1_caps at +08h
(starlet-sram-write32 #x0A4 #xE3A02003) ; R2 = CMD_COMPLETE|XFER_COMPLETE
(starlet-sram-write32 #x0A8 #xE58B2034) ; SDHC1_INT_STATUS_EN = 03h
(starlet-sram-write32 #x0AC #xE59F2160) ; R2 = 000001AAh
(starlet-sram-write32 #x0B0 #xE58B2008) ; SDHC1_ARG = 01AAh
(starlet-sram-write32 #x0B4 #xE3A02408) ; R2 = 08000000h (CMD8)
(starlet-sram-write32 #x0B8 #xE58B200C) ; SDHC1_CMD = CMD8
(starlet-sram-write32 #x0BC #xE59B2010) ; R2 = SDHC1_RESP0 (01AAh)
(starlet-sram-write32 #x0C0 #xE589200C) ; save sdhc1_resp0 at +0Ch
(starlet-sram-write32 #x0C4 #xE59B2030) ; R2 = SDHC1_INT_STATUS (1)
(starlet-sram-write32 #x0C8 #xE5892010) ; save sdhc1_intsts at +10h
(starlet-sram-write32 #x0CC #xE3A02003) ; R2 = 03h
(starlet-sram-write32 #x0D0 #xE58B2030) ; W1C SDHC1_INT_STATUS
;; OHCI1 (0D060000h)
(starlet-sram-write32 #x0D4 #xE59FB12C) ; R11 = OHCI1 (0D060000h)
(starlet-sram-write32 #x0D8 #xE59B2000) ; R2 = HcRevision (10h)
(starlet-sram-write32 #x0DC #xE5892014) ; save ohci1_rev at +14h
(starlet-sram-write32 #x0E0 #xE59B2048) ; R2 = HcRhDescriptorA (2)
(starlet-sram-write32 #x0E4 #xE5892018) ; save ohci1_rhdesca at +18h
(starlet-sram-write32 #x0E8 #xE3A02080) ; R2 = 80h (Operational)
(starlet-sram-write32 #x0EC #xE58B2004) ; HcControl = 80h
(starlet-sram-write32 #x0F0 #xE59B2004) ; readback HcControl
(starlet-sram-write32 #x0F4 #xE589201C) ; save ohci1_ctrl at +1Ch
;; AES-128-CBC 2-part chained encrypt + decrypt (0D020000h)
(starlet-sram-write32 #x0F8 #xE59FB10C) ; R11 = AES (0D020000h)
(starlet-sram-write32 #x0FC #xE59F2114) ; R2 = aes_k0
(starlet-sram-write32 #x100 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x104 #xE59F2110) ; R2 = aes_k1
(starlet-sram-write32 #x108 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x10C #xE59F210C) ; R2 = aes_k2
(starlet-sram-write32 #x110 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x114 #xE59F2108) ; R2 = aes_k3
(starlet-sram-write32 #x118 #xE58B200C) ; push AES_KEY
(starlet-sram-write32 #x11C #xE59F2104) ; R2 = aes_iv0
(starlet-sram-write32 #x120 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x124 #xE59F2100) ; R2 = aes_iv1
(starlet-sram-write32 #x128 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x12C #xE59F20FC) ; R2 = aes_iv2
(starlet-sram-write32 #x130 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x134 #xE59F20F8) ; R2 = aes_iv3
(starlet-sram-write32 #x138 #xE58B2010) ; push AES_IV
(starlet-sram-write32 #x13C #xE2882C01) ; R2 = 10004100h (pt)
(starlet-sram-write32 #x140 #xE58B2004) ; AES_SRC = pt
(starlet-sram-write32 #x144 #xE2882C02) ; R2 = 10004200h (ct_one)
(starlet-sram-write32 #x148 #xE58B2008) ; AES_DST = ct_one
(starlet-sram-write32 #x14C #xE59F20E4) ; R2 = 90000001h (2-blk enc)
(starlet-sram-write32 #x150 #xE58B2000) ; AES_CTRL = enc2
(starlet-sram-write32 #x154 #xE2882C01) ; R2 = 10004100h (pt0)
(starlet-sram-write32 #x158 #xE58B2004) ; AES_SRC = pt0
(starlet-sram-write32 #x15C #xE2882F88) ; R2 = 10004220h (ct_two0)
(starlet-sram-write32 #x160 #xE58B2008) ; AES_DST = ct_two0
(starlet-sram-write32 #x164 #xE59F20D0) ; R2 = 90000000h (1-blk enc)
(starlet-sram-write32 #x168 #xE58B2000) ; AES_CTRL = enc1
(starlet-sram-write32 #x16C #xE59F20CC) ; R2 = 94000000h (1-blk enc CHAIN_IV)
(starlet-sram-write32 #x170 #xE58B2000) ; AES_CTRL = enc1c
(starlet-sram-write32 #x174 #xE2890C02) ; R0 = 20004200h (ct_one)
(starlet-sram-write32 #x178 #xE2891F88) ; R1 = 20004220h (ct_two)
(starlet-sram-write32 #x17C #xEB000016) ; BL cmp8
(starlet-sram-write32 #x180 #xE5892020) ; save aes_chain_ok at +20h
(starlet-sram-write32 #x184 #xE2882F88) ; R2 = 10004220h (ct_two0)
(starlet-sram-write32 #x188 #xE58B2004) ; AES_SRC = ct_two0
(starlet-sram-write32 #x18C #xE2882F90) ; R2 = 10004240h (pt_out0)
(starlet-sram-write32 #x190 #xE58B2008) ; AES_DST = pt_out0
(starlet-sram-write32 #x194 #xE59F20A8) ; R2 = 98000000h (1-blk dec)
(starlet-sram-write32 #x198 #xE58B2000) ; AES_CTRL = dec1
(starlet-sram-write32 #x19C #xE59F20A4) ; R2 = 9C000000h (1-blk dec CHAIN_IV)
(starlet-sram-write32 #x1A0 #xE58B2000) ; AES_CTRL = dec1c
(starlet-sram-write32 #x1A4 #xE2890C01) ; R0 = 20004100h (pt)
(starlet-sram-write32 #x1A8 #xE2891F90) ; R1 = 20004240h (pt_out)
(starlet-sram-write32 #x1AC #xEB00000A) ; BL cmp8
(starlet-sram-write32 #x1B0 #xE5892024) ; save aes_dec_ok at +24h
;; Write GX color & IPC reply
(starlet-sram-write32 #x1B4 #xE59F2090) ; R2 = 2080E0FFh (RGBA8)
(starlet-sram-write32 #x1B8 #xE5892034) ; save gx_color at +34h
(starlet-sram-write32 #x1BC #xE59F208C) ; R2 = A5A50222h
(starlet-sram-write32 #x1C0 #xE5892004) ; save status at +04h
(starlet-sram-write32 #x1C4 #xE58A8008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x1C8 #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x1CC #xE58A400C) ; HW_IPC_ARMCTRL = IY1|Y1|X1
(starlet-sram-write32 #x1D0 #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x1D4 #xE58A4038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x1D8 #xE25EF004) ; SUBS PC, LR, #4
;; Subroutine cmp8 @ 1DCh (R0, R1 -> R2 = 1 if 8 words equal else 0)
(starlet-sram-write32 #x1DC #xE3A03008) ; R3 = 8 words
(starlet-sram-write32 #x1E0 #xE3A02001) ; R2 = 1 (match)
(starlet-sram-write32 #x1E4 #xE4904004) ; R4 = [R0], #4
(starlet-sram-write32 #x1E8 #xE4915004) ; R5 = [R1], #4
(starlet-sram-write32 #x1EC #xE1540005) ; CMP R4, R5
(starlet-sram-write32 #x1F0 #x13A02000) ; MOVNE R2, #0
(starlet-sram-write32 #x1F4 #xE2533001) ; SUBS R3, R3, #1
(starlet-sram-write32 #x1F8 #x1AFFFFF9) ; BNE cmp8_loop
(starlet-sram-write32 #x1FC #xE12FFF1E) ; BX LR
;; Literal pool @ 200h
(starlet-sram-write32 #x200 #x0D800000) ; hw_base
(starlet-sram-write32 #x204 #x0D080000) ; sdhc1_base
(starlet-sram-write32 #x208 #x0D060000) ; ohci1_base
(starlet-sram-write32 #x20C #x0D020000) ; aes_base
(starlet-sram-write32 #x210 #x00004000) ; l1_pa
(starlet-sram-write32 #x214 #x000001AA) ; sdhc1_arg
(starlet-sram-write32 #x218 #x00112233) ; aes_k0
(starlet-sram-write32 #x21C #x44556677) ; aes_k1
(starlet-sram-write32 #x220 #x8899AABB) ; aes_k2
(starlet-sram-write32 #x224 #xCCDDEEFF) ; aes_k3
(starlet-sram-write32 #x228 #x01020304) ; aes_iv0
(starlet-sram-write32 #x22C #x05060708) ; aes_iv1
(starlet-sram-write32 #x230 #x090A0B0C) ; aes_iv2
(starlet-sram-write32 #x234 #x0D0E0F10) ; aes_iv3
(starlet-sram-write32 #x238 #x90000001) ; aes_enc2
(starlet-sram-write32 #x23C #x90000000) ; aes_enc1
(starlet-sram-write32 #x240 #x94000000) ; aes_enc1c
(starlet-sram-write32 #x244 #x98000000) ; aes_dec1
(starlet-sram-write32 #x248 #x9C000000) ; aes_dec1c
(starlet-sram-write32 #x24C #x2080E0FF) ; gx_color (RGBA8)
(starlet-sram-write32 #x250 #xA5A50222) ; status_r1

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 4)
    (lwbrx 12 11 8)                      ; status (LE->BE) = A5A50222h
    (li 8 #x40) (stwbrx 12 11 8)         ; status_r1 = A5A50222h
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

;; 3. Broadway main at physical 00010000h (EA 80010000h):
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
          (stw 6 #x48 5)                      ; xfb_px = 0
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
        ;; EFB-to-XFB copy (8x8 starting at (2, 2)) into MEM1 XFB PA 00020000h
        (gx-bp-insns #x49 #x000802)
        (gx-bp-insns #x4A #x001C07)
        (gx-bp-insns #x4B #x001000)
        (gx-bp-insns #x4D #x000001)
        (gx-bp-insns #x4E #x000100)
        (gx-bp-insns #x53 #x000000)
        (gx-bp-insns #x54 #x000000)
        (gx-bp-insns #x52 #x004003)
        ;; Set VI_TFBL (CC00201Ch) = 00020000h (POFF=0, FBB=00020000h)
        '((lis 22 #xCC00) (ori 22 22 #x201C)
          (li 4 2) (sth 4 0 22)
          (li 4 0) (sth 4 2 22)
          ;; Peek EFB color pixel (5, 5) at C8005014h and store to +44h (BE)
          (lis 22 #xC800)
          (lwz 21 #x5014 22)
          (stw 21 #x44 5)
          ;; Verify rendered EFB pixel == FF2080E0h
          (lis 9 #xFF20) (ori 9 9 #x80E0)
          (cmpw 21 9) (bne fail)
          ;; Read copied YUYV XFB pixel pair at EA 80020000h and store to +48h (BE)
          (lis 22 #x8002)
          (lwz 23 0 22)
          (stw 23 #x48 5)
          ;; Verify YUYV XFB pair == 6FB86F4Fh
          (lis 9 #x6FB8) (ori 9 9 #x6F4F)
          (cmpw 23 9) (bne fail)
          ;; Verify Starlet SDHC1, OHCI1, AES-128-CBC chain & decrypt, MMU VA probes
          (li 8 #x08) (lwbrx 7 5 8)
          (lis 9 #x0100) (ori 9 9 #x32B2)
          (cmpw 7 9) (bne fail)               ; sdhc1_caps == 010032B2h
          (li 8 #x0C) (lwbrx 7 5 8)
          (cmpwi 7 #x1AA) (bne fail)          ; sdhc1_resp0 == 000001AAh
          (li 8 #x10) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)              ; sdhc1_intsts == 1
          (li 8 #x14) (lwbrx 7 5 8)
          (cmpwi 7 #x10) (bne fail)           ; ohci1_rev == 10h
          (li 8 #x18) (lwbrx 7 5 8)
          (cmpwi 7 2) (bne fail)              ; ohci1_rhdesca == 2
          (li 8 #x1C) (lwbrx 7 5 8)
          (cmpwi 7 #x80) (bne fail)           ; ohci1_ctrl == 80h
          (li 8 #x20) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)              ; aes_chain_ok == 1
          (li 8 #x24) (lwbrx 7 5 8)
          (cmpwi 7 1) (bne fail)              ; aes_dec_ok == 1
          (li 8 #x4C) (lwbrx 7 5 8)
          (lis 9 #x2000) (ori 9 9 #x4000)
          (cmpw 7 9) (bne fail)               ; req_va_saved == 20004000h
          (lis 9 #x600D) (ori 9 9 #x0222)
          (stw 9 #x3C 5)
          (b spin)
          fail
          (lis 9 #xDEAD) (ori 9 9 #x0222)
          (stw 9 #x3C 5)
          spin
          (b spin)))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway at 80010000h (away from Starlet L1 table at 00004000h..00007FFFh).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step 64)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution across IPC + SDHC1 + OHCI1 + AES + GX + XFB.
  (starlet-step-dual 4096 4)
  (let ((sctlr (mem2-read32-le #x10004050)))
    (format t "sdhc1-ohci1: caps ~8,'0X resp0 ~8,'0X intsts ~8,'0X rev ~8,'0X rhda ~8,'0X ctrl ~8,'0X~%"
            (mem2-read32-le #x10004008)
            (mem2-read32-le #x1000400C)
            (mem2-read32-le #x10004010)
            (mem2-read32-le #x10004014)
            (mem2-read32-le #x10004018)
            (mem2-read32-le #x1000401C))
    (format t "aes-cbc: chain-ok ~D dec-ok ~D~%"
            (mem2-read32-le #x10004020)
            (mem2-read32-le #x10004024))
    (format t "gx-xfb: color ~8,'0X efb ~8,'0X xfb ~8,'0X vi-fb ~8,'0X~%"
            (mem2-read32-le #x10004034)
            (sys.gc::gc-read32 #x10004044)
            (sys.gc::gc-read32 #x10004048)
            (sys.gc::vi-xfb-address 0))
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
