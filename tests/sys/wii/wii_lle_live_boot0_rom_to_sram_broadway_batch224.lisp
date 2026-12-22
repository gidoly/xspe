;;;; wii_lle_live_boot0_rom_to_sram_broadway_batch224.lisp - Wii LLE Batch 224:
;;;; Live Cold Boot0 ROM -> Stage-1 SRAM Handoff -> Starlet Releases Broadway -> Hollywood IPC
;;;;   - Starts with HW_BOOT0 = 0 (Boot0 ROM active at FFFF0000h) and Broadway held in
;;;;     hardware reset (HW_RESETS = FFFFFFDFh, bit 5 SRSTB_CPU = 0).
;;;;   - Live Starlet ARM926EJ-S executes directly from Boot0 ROM at FFFF0000h:
;;;;       1. Reads OTP word 0 (HW_OTP_CMD 0D8001ECh / HW_OTP_DATA 0D8001F0h) and writes
;;;;          otp0 + Boot0 stamp (B0070000h) into shared MEM2.
;;;;       2. Branches (BX R4) into Stage-1 SRAM code at 0D400200h (low SRAM, unaffected
;;;;          when Boot0 ROM is disabled).
;;;;   - Live Stage-1 SRAM code (0D400200h):
;;;;       1. Disables Boot0 ROM (HW_BOOT0 = 00001000h at 0D80018Ch), exposing internal
;;;;          SRAM vectors at FFFF0000h.
;;;;       2. Reads FFFF0018h to prove it now exposes the SRAM IRQ vector (EA000040h),
;;;;          stamps stage1_magic (B0070224h), enables IPC IRQ, releases Broadway from
;;;;          reset (HW_RESETS |= 20h -> FFFFFFFFh), and enters WFI.
;;;;   - Live Broadway PPC32 wakes from reset at EA 80010000h, rings Hollywood IPC to
;;;;     Starlet's SRAM IRQ vector (FFFF0018h), receives ACK (A5A50224h) via external IRQ,
;;;;     verifies Boot0/Stage-1 stamps + OTP word 0 + HW_BOOT0 == 1000h + FFFF0018h vector
;;;;     + HW_RESETS == FFFFFFFFh, and stamps verify = 600D0224h.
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
;;;   +00h: otp0          (Boot0    -> Broadway: 57494924h)
;;;   +04h: stage1_magic  (Stage-1  -> Broadway: B0070224h)
;;;   +08h: boot0_magic   (Boot0    -> Broadway: B0070000h)
;;;   +0Ch: boot0_post    (Stage-1  -> Broadway: 00001000h)
;;;   +10h: vec_irq_post  (Stage-1  -> Broadway: EA000040h)
;;;   +14h: rst_post      (Stage-1  -> Broadway: FFFFFFFFh)
;;;   +18h: ack_status    (Starlet  -> Broadway: A5A50224h)
;;;   +1Ch: done          (Broadway IRQ handler sets 1)
;;;   +20h: verify_ok     (Broadway main writes BE 600D0224h on pass)
;;;   +24h: status_irq    (Broadway IRQ handler saves A5A50224h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
(starlet-set-otp-word 0 #x57494924)

;; Clear shared mailbox words.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Clear pending Starlet/PI IRQs.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)

;; Hold Broadway in hardware reset (HW_RESETS bit 5 SRSTB_CPU = 0).
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Install Boot0 ROM image at FFFF0000h (active while HW_BOOT0 bit 12 == 0).
(starlet-boot0-write32 #x000 #xEA00000E) ; Reset -> boot0_start (040h)
(starlet-boot0-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-boot0-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-boot0-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-boot0-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-boot0-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-boot0-write32 #x018 #xEAFFFFFE) ; IRQ -> B . (replaced by SRAM after disable)
(starlet-boot0-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; boot0_start @ 040h
(starlet-boot0-write32 #x040 #xE59F0038) ; R0 = HW_BASE (0D800000h)
(starlet-boot0-write32 #x044 #xE59F1038) ; R1 = MB_PA (10004000h)
(starlet-boot0-write32 #x048 #xE3A02102) ; R2 = 80000000h (OTP read cmd, slot 0)
(starlet-boot0-write32 #x04C #xE58021EC) ; HW_OTP_CMD = 80000000h
(starlet-boot0-write32 #x050 #xE59031F0) ; R3 = HW_OTP_DATA (57494924h)
(starlet-boot0-write32 #x054 #xE5813000) ; save otp0 at +00h
(starlet-boot0-write32 #x058 #xE59F2028) ; R2 = B0070000h (boot0_magic)
(starlet-boot0-write32 #x05C #xE5812008) ; save boot0_magic at +08h
(starlet-boot0-write32 #x060 #xE59F4024) ; R4 = 0D400200h (Stage-1 SRAM entry)
(starlet-boot0-write32 #x064 #xE12FFF14) ; BX R4
;; Boot0 literal pool @ 080h
(starlet-boot0-write32 #x080 #x0D800000) ; hw_base
(starlet-boot0-write32 #x084 #x10004000) ; mb_pa
(starlet-boot0-write32 #x088 #xB0070000) ; boot0_magic
(starlet-boot0-write32 #x08C #x0D400200) ; stage1_entry

;; 2. Install Stage-1 SRAM vectors (000h..01Ch), IRQ handler (120h), and code (200h).
;;    Once HW_BOOT0 bit 12 is set, FFFF0000h exposes these SRAM vectors.
;;    IRQ handler @ 120h is straight-line (never clobbers LR_irq with BL).
(starlet-sram-write32 #x000 #xEAFFFFFE) ; Reset -> B .
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .
;; IRQ handler @ 120h (straight-line, no BL)
(starlet-sram-write32 #x120 #xE59FA028) ; R10 = HW_BASE (0D800000h)
(starlet-sram-write32 #x124 #xE59A8000) ; R8 = HW_IPC_PPCMSG (10004000h)
(starlet-sram-write32 #x128 #xE59F2024) ; R2 = A5A50224h
(starlet-sram-write32 #x12C #xE5882018) ; save ack_status at +18h
(starlet-sram-write32 #x130 #xE58A8008) ; HW_IPC_ARMMSG = 10004000h
(starlet-sram-write32 #x134 #xE3A04015) ; R4 = IY1|Y1|X1
(starlet-sram-write32 #x138 #xE58A400C) ; HW_IPC_ARMCTRL = IY1|Y1|X1
(starlet-sram-write32 #x13C #xE3A04101) ; R4 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x140 #xE58A4038) ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x144 #xE25EF004) ; SUBS PC, LR, #4
;; IRQ literal pool @ 150h
(starlet-sram-write32 #x150 #x0D800000) ; hw_base
(starlet-sram-write32 #x154 #xA5A50224) ; ack_status
;; Stage-1 SRAM entry @ 200h (physical 0D400200h)
(starlet-sram-write32 #x200 #xE59F0058) ; R0 = HW_BASE (0D800000h)
(starlet-sram-write32 #x204 #xE59F1058) ; R1 = MB_PA (10004000h)
(starlet-sram-write32 #x208 #xE3A02C10) ; R2 = 00001000h (HW_BOOT0 disable bit 12)
(starlet-sram-write32 #x20C #xE580218C) ; HW_BOOT0 = 1000h (unmap Boot0 ROM)
(starlet-sram-write32 #x210 #xE590318C) ; R3 = HW_BOOT0 readback
(starlet-sram-write32 #x214 #xE581300C) ; save boot0_post at +0Ch
(starlet-sram-write32 #x218 #xE59F4048) ; R4 = FFFF0018h (high IRQ vector)
(starlet-sram-write32 #x21C #xE5943000) ; R3 = [FFFF0018h] (now SRAM EA000040h)
(starlet-sram-write32 #x220 #xE5813010) ; save vec_irq_post at +10h
(starlet-sram-write32 #x224 #xE59F2040) ; R2 = B0070224h (stage1_magic)
(starlet-sram-write32 #x228 #xE5812004) ; save stage1_magic at +04h
(starlet-sram-write32 #x22C #xE3A02010) ; R2 = IY1
(starlet-sram-write32 #x230 #xE580200C) ; HW_IPC_ARMCTRL = IY1
(starlet-sram-write32 #x234 #xE3A02101) ; R2 = 40000000h (+hw-irq-ipc+)
(starlet-sram-write32 #x238 #xE580203C) ; HW_ARMIRQMASK = +hw-irq-ipc+
(starlet-sram-write32 #x23C #xE321F053) ; MSR CPSR_c, #0x53 ; SVC, IRQ enabled
(starlet-sram-write32 #x240 #xE5902194) ; R2 = HW_RESETS (FFFFFFDFh)
(starlet-sram-write32 #x244 #xE3822020) ; ORR R2, R2, #0x20 (set SRSTB_CPU = 1)
(starlet-sram-write32 #x248 #xE5802194) ; HW_RESETS = FFFFFFFFh (release Broadway)
(starlet-sram-write32 #x24C #xE5812014) ; save rst_post at +14h
(starlet-sram-write32 #x250 #xE3A02000) ; R2 = 0
(starlet-sram-write32 #x254 #xEE070F90) ; WFI
(starlet-sram-write32 #x258 #xEAFFFFFD) ; B wfi_loop (254h)
;; Stage-1 literal pool @ 260h
(starlet-sram-write32 #x260 #x0D800000) ; hw_base
(starlet-sram-write32 #x264 #x10004000) ; mb_pa
(starlet-sram-write32 #x268 #xFFFF0018) ; high_irq_vec
(starlet-sram-write32 #x26C #xB0070224) ; stage1_magic

;; 3. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x18)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50224h
    (li 8 #x24) (stwbrx 12 11 8)         ; status_irq = A5A50224h
    (li 9 1)
    (li 8 #x1C) (stwbrx 9 11 8)          ; done = 1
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
    ;; Send IPC ping to Starlet's SRAM IRQ vector (FFFF0018h)
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait_ack
    (li 8 #x1C) (lwbrx 7 5 8)
    (cmpwi 7 0)
    (beq wait_ack)
    ;; Verify Boot0 OTP/stamp, Stage-1 stamp, HW_BOOT0 == 1000h, FFFF0018h vector,
    ;; HW_RESETS == FFFFFFFFh, and IPC ACK via SRAM IRQ handler
    (li 8 #x00) (lwbrx 7 5 8)
    (lis 9 #x5749) (ori 9 9 #x4924)
    (cmpw 7 9) (bne fail)               ; otp0 == 57494924h
    (li 8 #x04) (lwbrx 7 5 8)
    (lis 9 #xB007) (ori 9 9 #x0224)
    (cmpw 7 9) (bne fail)               ; stage1_magic == B0070224h
    (li 8 #x08) (lwbrx 7 5 8)
    (lis 9 #xB007)
    (cmpw 7 9) (bne fail)               ; boot0_magic == B0070000h
    (li 8 #x0C) (lwbrx 7 5 8)
    (cmpwi 7 #x1000) (bne fail)        ; boot0_post == 00001000h
    (li 8 #x10) (lwbrx 7 5 8)
    (lis 9 #xEA00) (ori 9 9 #x0040)
    (cmpw 7 9) (bne fail)               ; vec_irq_post == EA000040h
    (li 8 #x14) (lwbrx 7 5 8)
    (cmpwi 7 -1) (bne fail)             ; rst_post == FFFFFFFFh
    (li 8 #x24) (lwbrx 7 5 8)
    (lis 9 #xA5A5) (ori 9 9 #x0224)
    (cmpw 7 9) (bne fail)               ; status_irq == A5A50224h
    (lis 9 #x600D) (ori 9 9 #x0224)
    (stw 9 #x20 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0224)
    (stw 9 #x20 5)
    spin
    (b spin))
  #x80010000))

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
    ;; Now run live dual-CPU interleaved execution: Boot0 -> Stage-1 SRAM -> Broadway -> IPC.
    (starlet-step-dual 4096 4)
    (format t "boot0-pre: reg ~8,'0X active ~D w0 ~8,'0X~%"
            boot0-pre boot0-act-pre boot0-w0)
    (format t "cold-reset: pre ~8,'0X held ~D pc-held ~8,'0X was-reset ~D post ~8,'0X~%"
            rst-pre held-pre pc-held was-reset (mem2-read32-le #x10004014))
    (format t "boot0-handoff: otp0 ~8,'0X boot0-magic ~8,'0X stage1-magic ~8,'0X reg ~8,'0X active ~D vec18 ~8,'0X~%"
            (mem2-read32-le #x10004000)
            (mem2-read32-le #x10004008)
            (mem2-read32-le #x10004004)
            (mem2-read32-le #x1000400C)
            (starlet-boot0-active-p)
            (mem2-read32-le #x10004010))
    (format t "boot-ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
            (mem2-read32-le #x10004018)
            (mem2-read32-le #x10004024)
            (mem2-read32-le #x1000401C)
            (sys.gc::gc-read32 #x10004020))
    (format t "irqs: armirq ~8,'0X ppcirq ~8,'0X~%"
            (sys.gc::hw-read32 #x038)
            (sys.gc::hw-read32 #x030))
    (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
            *starlet-unmapped*
            sys.gc::*gc-unmapped*
            sys.gc::*io-unknown-count*)))
