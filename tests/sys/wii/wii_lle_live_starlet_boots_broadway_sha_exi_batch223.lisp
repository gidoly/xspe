;;;; wii_lle_live_starlet_boots_broadway_sha_exi_batch223.lisp - Wii LLE Batch 223:
;;;; Live Starlet-Bootstraps-Broadway Cold Reset Release (HW_RESETS.SRSTB_CPU 0 -> 1)
;;;; + 2-Block Chained Hollywood SHA-1 + Hollywood GPIO IRQ + Broadway EXI Ch0Dev1 SRAM
;;;;   - Starts with Broadway held in hardware reset (HW_RESETS = FFFFFFDFh, bit 5 = 0).
;;;;   - Confirms Broadway does not advance past 80010000h during initial starlet-step-dual.
;;;;   - Live Starlet ARM926EJ-S executes first:
;;;;       1. Captures and W1Cs Hollywood GPIO IRQ (+hw-irq-arm-gpio+, bit 11 = 00000800h).
;;;;       2. Hashes a 128-byte (2 x 64B) Broadway boot payload in MEM2 (10004100h) using
;;;;          2-block chained Hollywood SHA-1 (0D030000h), verifying SRC auto-advances to
;;;;          10004180h and SHA IRQ fires on block 1.
;;;;       3. Writes the 5-word SHA-1 digest and boot magic (B0070223h) into shared MEM2.
;;;;       4. Configures IPC IRQ, releases Broadway from reset by setting HW_RESETS bit 5
;;;;          (SRSTB_CPU = 1 -> FFFFFFFFh), and enters WFI waiting for Broadway's IPC ping.
;;;;   - Live Broadway PPC32 wakes from reset at EA 80010000h, reads Starlet's boot magic
;;;;     and SHA-1 digest, performs an EXI Ch0Dev1 SRAM header read (CC006800h -> 002CFFD0h),
;;;;     rings Hollywood IPC (cmd = 1), receives Starlet's ACK (A5A50223h) via external IRQ,
;;;;     verifies all results, and stamps verify = 600D0223h.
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Broadway EA D0004000h):
;;;   +00h: cmd           (Broadway -> Starlet: 1)
;;;   +04h: boot_magic    (Starlet  -> Broadway: B0070223h)
;;;   +08h: sha_h0        (93897D92h)
;;;   +0Ch: sha_h1        (BA71BE70h)
;;;   +10h: sha_h2        (21007E6Dh)
;;;   +14h: sha_h3        (93266A12h)
;;;   +18h: sha_h4        (8F653C38h)
;;;   +1Ch: sha_src_post  (10004180h)
;;;   +20h: sha_irq_seen  (00000008h)
;;;   +24h: rst_post      (FFFFFFFFh)
;;;   +28h: sram_hdr      (Broadway BE: 002CFFD0h)
;;;   +2Ch: exi_csr       (Broadway BE: 0000010Ch)
;;;   +30h: gpio_irq_seen (00000800h)
;;;   +34h: ack_status    (Starlet  -> Broadway: A5A50223h)
;;;   +38h: done          (Broadway IRQ handler sets 1)
;;;   +3Ch: verify_ok     (Broadway main writes BE 600D0223h on pass)
;;;   +40h: status_irq    (Broadway IRQ handler saves A5A50223h)
;;;
;;; Boot payload in MEM2:
;;;   10004100h..17Fh: 128-byte boot payload (0x30 + i) & 0xFF

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)

;; Seed 128-byte (2 x 64B) Broadway boot payload in MEM2.
(dotimes (i 128)
  (sys.gc::gc-write8 (+ #x10004100 i) (logand (+ #x30 i) #xFF)))

;; Clear shared mailbox words.
(dotimes (i 20)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Clear pending Starlet/PI IRQs before priming Hollywood GPIO IRQ.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x0EC #x00000001) ; HW_GPIO_INTLVL bit 0 = high/rising
(sys.gc::hw-write32 #x0F4 #x00000001) ; HW_GPIO_INTMASK bit 0 enable
(sys.gc::hw-gpio-drive #x00000001 #x00000001)

;; Hold Broadway in hardware reset (HW_RESETS bit 5 SRSTB_CPU = 0).
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Install Starlet ARM926EJ-S cold-boot & IPC ACK program in internal SRAM (FFFF0000h):
;;    IRQ handler @ 120h is straight-line (never clobbers LR_irq with BL).
(starlet-sram-write32 #x000 #xEA00000E) ; Reset -> reset (040h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; Reset handler @ 040h
(starlet-sram-write32 #x040 #xE59F0108) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x044 #xE59F110C) ; R1 = MB_PA (10004000h)
(starlet-sram-write32 #x048 #xE59F4104) ; R4 = SHA_BASE (0D030000h)
(starlet-sram-write32 #x04C #xE5902038) ; R2 = HW_ARMIRQFLAG
(starlet-sram-write32 #x050 #xE5812030) ; save gpio_irq_seen at +30h
(starlet-sram-write32 #x054 #xE3A02001) ; R2 = 1
(starlet-sram-write32 #x058 #xE58020F0) ; W1C HW_GPIO_INTFLAG bit 0
(starlet-sram-write32 #x05C #xE3A02B02) ; R2 = 00000800h (+hw-irq-arm-gpio+)
(starlet-sram-write32 #x060 #xE5802038) ; W1C HW_ARMIRQFLAG.GPIO
(starlet-sram-write32 #x064 #xE59F20F4) ; R2 = SHA_H0
(starlet-sram-write32 #x068 #xE5842008) ; HW_SHA_H0
(starlet-sram-write32 #x06C #xE59F20F0) ; R2 = SHA_H1
(starlet-sram-write32 #x070 #xE584200C) ; HW_SHA_H1
(starlet-sram-write32 #x074 #xE59F20EC) ; R2 = SHA_H2
(starlet-sram-write32 #x078 #xE5842010) ; HW_SHA_H2
(starlet-sram-write32 #x07C #xE59F20E8) ; R2 = SHA_H3
(starlet-sram-write32 #x080 #xE5842014) ; HW_SHA_H3
(starlet-sram-write32 #x084 #xE59F20E4) ; R2 = SHA_H4
(starlet-sram-write32 #x088 #xE5842018) ; HW_SHA_H4
(starlet-sram-write32 #x08C #xE59F20C8) ; R2 = 10004100h
(starlet-sram-write32 #x090 #xE5842004) ; HW_SHA_SRC = 10004100h
(starlet-sram-write32 #x094 #xE59F20D8) ; R2 = 80000000h (EXEC, 1 blk, no IRQ)
(starlet-sram-write32 #x098 #xE5842000) ; HW_SHA_CTRL blk 0
(starlet-sram-write32 #x09C #xE59F20D4) ; R2 = C0000000h (EXEC|IRQ, 1 blk chained)
(starlet-sram-write32 #x0A0 #xE5842000) ; HW_SHA_CTRL blk 1
(starlet-sram-write32 #x0A4 #xE5942008) ; R2 = HW_SHA_H0
(starlet-sram-write32 #x0A8 #xE5812008) ; save H0 at +08h
(starlet-sram-write32 #x0AC #xE594200C) ; R2 = HW_SHA_H1
(starlet-sram-write32 #x0B0 #xE581200C) ; save H1 at +0Ch
(starlet-sram-write32 #x0B4 #xE5942010) ; R2 = HW_SHA_H2
(starlet-sram-write32 #x0B8 #xE5812010) ; save H2 at +10h
(starlet-sram-write32 #x0BC #xE5942014) ; R2 = HW_SHA_H3
(starlet-sram-write32 #x0C0 #xE5812014) ; save H3 at +14h
(starlet-sram-write32 #x0C4 #xE5942018) ; R2 = HW_SHA_H4
(starlet-sram-write32 #x0C8 #xE5812018) ; save H4 at +18h
(starlet-sram-write32 #x0CC #xE5942004) ; R2 = HW_SHA_SRC post (10004180h)
(starlet-sram-write32 #x0D0 #xE581201C) ; save sha_src_post at +1Ch
(starlet-sram-write32 #x0D4 #xE5902038) ; R2 = HW_ARMIRQFLAG
(starlet-sram-write32 #x0D8 #xE5812020) ; save sha_irq_seen at +20h
(starlet-sram-write32 #x0DC #xE3A02008) ; R2 = 8 (+hw-irq-sha+)
(starlet-sram-write32 #x0E0 #xE5802038) ; W1C HW_ARMIRQFLAG.SHA
(starlet-sram-write32 #x0E4 #xE59F2090) ; R2 = B0070223h
(starlet-sram-write32 #x0E8 #xE5812004) ; save boot_magic at +04h
(starlet-sram-write32 #x0EC #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x0F0 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x0F4 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x0F8 #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x0FC #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x100 #xE5902194) ; R2 = HW_RESETS (FFFFFFDFh)
(starlet-sram-write32 #x104 #xE3822020) ; ORR R2, R2, #0x20 (set SRSTB_CPU = 1)
(starlet-sram-write32 #x108 #xE5802194) ; HW_RESETS = FFFFFFFFh (release Broadway)
(starlet-sram-write32 #x10C #xE5812024) ; save rst_post at +24h
(starlet-sram-write32 #x110 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x114 #xEE070F90) ; WFI
(starlet-sram-write32 #x118 #xEAFFFFFD) ; B wfi_loop
;; IRQ handler @ 120h (straight-line, no BL)
(starlet-sram-write32 #x120 #xE59FA028) ; R10 = HW_BASE (0D800000h)
(starlet-sram-write32 #x124 #xE59A8000) ; R8 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x128 #xE59F2050) ; R2 = A5A50223h
(starlet-sram-write32 #x12C #xE5882034) ; save ack_status at +34h
(starlet-sram-write32 #x130 #xE58A8008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x134 #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x138 #xE58A400C) ; HW_IPC_ARMCTRL = IY1|Y1|X1
(starlet-sram-write32 #x13C #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x140 #xE58A4038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x144 #xE25EF004) ; SUBS PC, LR, #4
;; Literal pool @ 150h
(starlet-sram-write32 #x150 #x0D800000) ; hw_base
(starlet-sram-write32 #x154 #x0D030000) ; sha_base
(starlet-sram-write32 #x158 #x10004000) ; mb_pa
(starlet-sram-write32 #x15C #x10004100) ; sha_src
(starlet-sram-write32 #x160 #x67452301) ; sha_h0
(starlet-sram-write32 #x164 #xEFCDAB89) ; sha_h1
(starlet-sram-write32 #x168 #x98BADCFE) ; sha_h2
(starlet-sram-write32 #x16C #x10325476) ; sha_h3
(starlet-sram-write32 #x170 #xC3D2E1F0) ; sha_h4
(starlet-sram-write32 #x174 #x80000000) ; sha_ctrl0 (EXEC, 1 blk, no IRQ)
(starlet-sram-write32 #x178 #xC0000000) ; sha_ctrl1 (EXEC|IRQ, 1 blk chained)
(starlet-sram-write32 #x17C #xB0070223) ; boot_magic
(starlet-sram-write32 #x180 #xA5A50223) ; ack_status

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x34)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50223h
    (li 8 #x40) (stwbrx 12 11 8)         ; status_irq = A5A50223h
    (li 9 1)
    (li 8 #x38) (stwbrx 9 11 8)          ; done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000) (ori 9 9 #x0008)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (IPC|SHA)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
    (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = MB_EA (D0004000h)
    ;; Exercise EXI Ch0Dev1 SRAM header read (CC006800h)
    (lis 17 #xCC00) (ori 17 17 #x6800)
    (li 4 #x0104) (stw 4 #x00 17)       ; EXI0_CSR = CS1|TCINTMSK
    (lis 4 #x2000) (ori 4 4 #x0100)
    (stw 4 #x10 17)                     ; EXI0_DATA = CMD_SRAM (20000100h)
    (li 4 #x35) (stw 4 #x0C 17)         ; EXI0_CR = TSTART|RW=1|TLEN=3
    (li 4 #x31) (stw 4 #x0C 17)         ; EXI0_CR = TSTART|RW=0|TLEN=3
    (lwz 21 #x10 17)                    ; sram_hdr = 002CFFD0h
    (lwz 22 #x00 17)                    ; exi_csr  = 0000010Ch
    (stw 21 #x28 5)                     ; save sram_hdr (BE) at +28h
    (stw 22 #x2C 5)                     ; save exi_csr  (BE) at +2Ch
    (li 4 #x0C) (stw 4 #x00 17)         ; EXI0_CSR = desel|W1C
    ;; Send IPC boot-done ping (cmd=1) to Starlet
    (li 6 1) (li 8 0) (stwbrx 6 5 8)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_ack
    (li 8 #x38) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_ack)
    ;; Verify Starlet boot magic, SHA-1 chained result, GPIO IRQ, reset release, EXI SRAM, ACK
    (li 8 #x04) (lwbrx 7 5 8)
    (lis 9 #xB007) (ori 9 9 #x0223)
    (cmpw 7 9) (bne fail)               ; boot_magic == B0070223h
    (li 8 #x1C) (lwbrx 7 5 8)
    (lis 9 #x1000) (ori 9 9 #x4180)
    (cmpw 7 9) (bne fail)               ; sha_src_post == 10004180h
    (li 8 #x20) (lwbrx 7 5 8)
    (cmpwi 7 #x08) (bne fail)           ; sha_irq_seen == 00000008h
    (li 8 #x24) (lwbrx 7 5 8)
    (cmpwi 7 -1) (bne fail)             ; rst_post == FFFFFFFFh
    (li 8 #x30) (lwbrx 7 5 8)
    (cmpwi 7 #x0800) (bne fail)         ; gpio_irq_seen == 00000800h
    (lis 9 #x002C) (ori 9 9 #xFFD0)
    (cmpw 21 9) (bne fail)              ; sram_hdr == 002CFFD0h
    (cmpwi 22 #x010C) (bne fail)        ; exi_csr == 0000010Ch
    (li 8 #x40) (lwbrx 7 5 8)
    (lis 9 #xA5A5) (ori 9 9 #x0223)
    (cmpw 7 9) (bne fail)               ; status_irq == A5A50223h
    (lis 9 #x600D) (ori 9 9 #x0223)
    (stw 9 #x3C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0223)
    (stw 9 #x3C 5)
    spin
    (b spin))
  #x80010000))

;; 4. Start Broadway PC at 80010000h while held in hardware reset.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(let ((rst-pre (sys.gc::hw-read32 #x194))
      (held-pre (if (sys.gc::hw-ppc-in-reset-p) 1 0)))
  ;; Run 16 dual-CPU steps with arm_per_ppc=0: Broadway must stay frozen at 80010000h.
  (starlet-step-dual 16 0)
  (let ((pc-held (sys.gc::ppu-pc sys.gc::*cpu*))
        (was-reset *starlet-ppc-was-reset*))
    ;; Now run live dual-CPU interleaved execution: Starlet releases Broadway, both handshake via IPC.
    (starlet-step-dual 4096 4)
    (format t "cold-reset: pre ~8,'0X held ~D pc-held ~8,'0X was-reset ~D post ~8,'0X~%"
            rst-pre held-pre pc-held was-reset (mem2-read32-le #x10004024))
    (format t "gpio-sha: gpio-irq ~8,'0X sha-irq ~8,'0X sha-src ~8,'0X~%"
            (mem2-read32-le #x10004030)
            (mem2-read32-le #x10004020)
            (mem2-read32-le #x1000401C))
    (format t "sha1-2blk: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            (mem2-read32-le #x10004008)
            (mem2-read32-le #x1000400C)
            (mem2-read32-le #x10004010)
            (mem2-read32-le #x10004014)
            (mem2-read32-le #x10004018))
    (format t "exi-sram: hdr ~8,'0X csr ~8,'0X~%"
            (sys.gc::gc-read32 #x10004028)
            (sys.gc::gc-read32 #x1000402C))
    (format t "boot-ipc: magic ~8,'0X ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
            (mem2-read32-le #x10004004)
            (mem2-read32-le #x10004034)
            (mem2-read32-le #x10004040)
            (mem2-read32-le #x10004038)
            (sys.gc::gc-read32 #x1000403C))
    (format t "irqs: armirq ~8,'0X ppcirq ~8,'0X~%"
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
