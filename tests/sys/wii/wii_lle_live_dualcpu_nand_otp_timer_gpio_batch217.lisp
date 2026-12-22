;;;; wii_lle_live_dualcpu_nand_otp_timer_gpio_batch217.lisp - Wii LLE Batch 217:
;;;; Live dual-CPU Broadway PPC32 + Starlet ARM926EJ-S Hollywood IPC round-trip
;;;; driving Hollywood NAND Flash DMA (#x0D010000), OTP (#x0D8001EC/#x0D8001F0),
;;;; GPIO (#x0D8000E0..E8), and Hardware Timer Alarm IRQ (#x0D800010/#x0D800014).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun write-ppc-words (pa words)
  (let ((a pa))
    (dolist (w words)
      (sys.gc::gc-write32 a w)
      (setq a (+ a 4)))))

;;; ==== Live Dual-CPU Broadway <-> Starlet IPC + NAND + OTP + GPIO + Timer Round-Trip ====
;;; Memory map (MEM2 shared between Broadway EA D0004000h / PA 10004000h and Starlet PA 10004000h):
;;;   10004000h: cmd             (Broadway -> Starlet: 00000002h)
;;;   10004004h: status          (Starlet  -> Broadway: A5A50002h)
;;;   10004008h: nand-irq-seen   (Starlet captures HW_ARMIRQFLAG after NAND EXEC: 40000002h)
;;;   1000400Ch: timer-irq-count (Starlet timer IRQ handler increments: 1)
;;;   10004010h: status-irq      (Broadway IPC IRQ handler saves status)
;;;   10004014h: done            (Broadway IPC IRQ handler sets 1)
;;;   10004018h: timer-irq-flag  (Starlet timer IRQ handler captures HW_ARMIRQFLAG: 00000001h)
;;;   1000401Ch: verify-ok       (Broadway main writes 600D0217h on pass, DEAD0217h on mismatch)
;;;   10004020h..1000402Ch:      OTP words 0..3 read via HW_OTP_CMD/HW_OTP_DATA
;;;   10004030h: gpio-out        (HW_GPIO_OUT readback: 0000005Ah)
;;;   10004034h: gpio-dir        (HW_GPIO_DIR readback: 000000FFh)
;;;   10004038h: gpio-in         (HW_GPIO_IN  readback: 0000035Ah)
;;;   1000403Ch: alarm-val       (HW_ALARM armed value: 00000102h)
;;;   10004040h: req-pa-saved    (saved req_pa: 10004000h)
;;;   10004100h..1000413Fh:      64B NAND page 3 DMA destination buffer in MEM2

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)
;; Disable boot0 ROM so Starlet executes internal SRAM at FFFF0000h.
(sys.gc::hw-write32 #x18C #x1000)
;; Enable Starlet big-endian mode (CP15 SCTLR.B = 1) to match Broadway MEM2 word order.
(setf (aref (arm-cp15 *starlet*) +cp15-control+)
      (logior (aref (arm-cp15 *starlet*) +cp15-control+) #x80))

;; Seed NAND page 3 with 16 big-endian words (4E414E00h + i, "NAN\0"..).
(dotimes (i 16)
  (let ((w (+ #x4E414E00 i))
        (off (ash i 2)))
    (starlet-nand-poke8 3 off       (logand (ash w -24) #xFF))
    (starlet-nand-poke8 3 (+ off 1) (logand (ash w -16) #xFF))
    (starlet-nand-poke8 3 (+ off 2) (logand (ash w -8) #xFF))
    (starlet-nand-poke8 3 (+ off 3) (logand w #xFF))))

;; Seed Hollywood OTP words 0..3.
(starlet-set-otp-word 0 #x11223344)
(starlet-set-otp-word 1 #x55667788)
(starlet-set-otp-word 2 #x99AABBCC)
(starlet-set-otp-word 3 #xDDEEFF00)

;; Drive external input pins bits 8..9 (mask 00000300h) high on Starlet GPIO.
(sys.gc::hw-gpio-drive #x300 #x300)

;; Starlet vector table at FFFF0000h (SRAM offset 0):
(starlet-sram-write32 #x00 #xEA00000E)  ; Reset -> FFFF0040h
(starlet-sram-write32 #x04 #xEAFFFFFE)  ; UND   -> B .
(starlet-sram-write32 #x08 #xEAFFFFFE)  ; SVC   -> B .
(starlet-sram-write32 #x0C #xEAFFFFFE)  ; PABT  -> B .
(starlet-sram-write32 #x10 #xEAFFFFFE)  ; DABT  -> B .
(starlet-sram-write32 #x14 #xEAFFFFFE)  ; rsvd  -> B .
(starlet-sram-write32 #x18 #xEA000018)  ; IRQ   -> FFFF0080h
(starlet-sram-write32 #x1C #xEAFFFFFE)  ; FIQ   -> B .

;; Starlet reset handler at FFFF0040h:
;;   enable HW_IPC_ARMCTRL.IY1 (#x10), HW_ARMIRQMASK = +hw-irq-ipc+, clear CPSR.I, enter WFI loop
(starlet-sram-write32 #x40 #xE59F0020)  ; LDR R0, [PC, #0x20]   ; -> 0D800000h
(starlet-sram-write32 #x44 #xE3A01010)  ; MOV R1, #0x10         ; IY1
(starlet-sram-write32 #x48 #xE580100C)  ; STR R1, [R0, #0x0C]   ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x4C #xE3A01101)  ; MOV R1, #0x40000000   ; +hw-irq-ipc+
(starlet-sram-write32 #x50 #xE580103C)  ; STR R1, [R0, #0x3C]   ; HW_ARMIRQMASK
(starlet-sram-write32 #x54 #xE321F053)  ; MSR CPSR_c, #0x53     ; SVC, IRQ enabled
(starlet-sram-write32 #x58 #xE3A00000)  ; MOV R0, #0
(starlet-sram-write32 #x5C #xEE070F90)  ; MCR p15,0,R0,c7,c0,4  ; WFI
(starlet-sram-write32 #x60 #xEAFFFFFD)  ; B FFFF005Ch
(starlet-sram-write32 #x68 #x0D800000)  ; Hollywood MMIO base

;; Starlet IRQ handler at FFFF0080h:
;;   If HW_ARMIRQFLAG bit 0 (+hw-irq-timer+) is set -> timer_irq (FFFF013Ch).
;;   Otherwise IPC IRQ: DMA NAND page 3 -> req_pa+100h, capture & W1C NAND IRQ,
;;   read OTP words 0..3 via HW_OTP_CMD/HW_OTP_DATA, configure & read GPIO OUT/DIR/IN,
;;   save req_pa to MEM2 and SRAM[800h], arm HW_ALARM = HW_TIMER + 2, enable IPC|TIMER IRQs,
;;   W1C IPC IRQ, return to WFI.
;;   timer_irq: capture flag & bump count, W1C TIMER IRQ, write status = cmd ^ A5A50000h,
;;   reply via HW_IPC_ARMMSG/ARMCTRL (IY1|Y1|X1), SUBS PC, LR, #4.
(starlet-sram-write32 #x080 #xE59F00F8) ; LDR R0, =0D800000h (HW_BASE)
(starlet-sram-write32 #x084 #xE5906038) ; LDR R6, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x088 #xE3160001) ; TST R6, #1 (+hw-irq-timer+)
(starlet-sram-write32 #x08C #x1A00002A) ; BNE FFFF013Ch (timer_irq)
(starlet-sram-write32 #x090 #xE5901000) ; LDR R1, [R0, #0x00] (HW_IPC_PPCMSG = req_pa)
(starlet-sram-write32 #x094 #xE59F40E8) ; LDR R4, =0D010000h (NAND_BASE)
(starlet-sram-write32 #x098 #xE3A02003) ; MOV R2, #3 (page 3)
(starlet-sram-write32 #x09C #xE584200C) ; STR R2, [R4, #0x0C] (HW_NAND_ADDR1)
(starlet-sram-write32 #x0A0 #xE2812C01) ; ADD R2, R1, #0x100 (req_pa + 100h)
(starlet-sram-write32 #x0A4 #xE5842010) ; STR R2, [R4, #0x10] (HW_NAND_DATABUF)
(starlet-sram-write32 #x0A8 #xE59F20D8) ; LDR R2, =D0000040h (EXEC|IRQ|RD|CMD=00h|LEN=64)
(starlet-sram-write32 #x0AC #xE5842000) ; STR R2, [R4, #0x00] (HW_NAND_CTRL)
(starlet-sram-write32 #x0B0 #xE5906038) ; LDR R6, [R0, #0x38] (HW_ARMIRQFLAG)
(starlet-sram-write32 #x0B4 #xE5816008) ; STR R6, [R1, #0x08] (save nand_irq_seen)
(starlet-sram-write32 #x0B8 #xE3A06002) ; MOV R6, #0x02 (+hw-irq-nand+)
(starlet-sram-write32 #x0BC #xE5806038) ; STR R6, [R0, #0x38] (W1C NAND IRQ)
(starlet-sram-write32 #x0C0 #xE3A02000) ; MOV R2, #0 (OTP index)
(starlet-sram-write32 #x0C4 #xE2813020) ; ADD R3, R1, #0x20 (req_pa + 20h)
(starlet-sram-write32 #x0C8 #xE3826102) ; ORR R6, R2, #0x80000000
(starlet-sram-write32 #x0CC #xE58061EC) ; STR R6, [R0, #0x1EC] (HW_OTP_CMD)
(starlet-sram-write32 #x0D0 #xE59061F0) ; LDR R6, [R0, #0x1F0] (HW_OTP_DATA)
(starlet-sram-write32 #x0D4 #xE7836102) ; STR R6, [R3, R2, LSL #2]
(starlet-sram-write32 #x0D8 #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #x0DC #xE3520004) ; CMP R2, #4
(starlet-sram-write32 #x0E0 #xBAFFFFF8) ; BLT FFFF00C8h
(starlet-sram-write32 #x0E4 #xE3A060FF) ; MOV R6, #0xFF
(starlet-sram-write32 #x0E8 #xE58060E4) ; STR R6, [R0, #0xE4] (HW_GPIO_DIR)
(starlet-sram-write32 #x0EC #xE3A0605A) ; MOV R6, #0x5A
(starlet-sram-write32 #x0F0 #xE58060E0) ; STR R6, [R0, #0xE0] (HW_GPIO_OUT)
(starlet-sram-write32 #x0F4 #xE59060E0) ; LDR R6, [R0, #0xE0] (readback HW_GPIO_OUT)
(starlet-sram-write32 #x0F8 #xE5816030) ; STR R6, [R1, #0x30] (save gpio_out)
(starlet-sram-write32 #x0FC #xE59060E4) ; LDR R6, [R0, #0xE4] (readback HW_GPIO_DIR)
(starlet-sram-write32 #x100 #xE5816034) ; STR R6, [R1, #0x34] (save gpio_dir)
(starlet-sram-write32 #x104 #xE59060E8) ; LDR R6, [R0, #0xE8] (read HW_GPIO_IN)
(starlet-sram-write32 #x108 #xE5816038) ; STR R6, [R1, #0x38] (save gpio_in)
(starlet-sram-write32 #x10C #xE5811040) ; STR R1, [R1, #0x40] (save req_pa)
(starlet-sram-write32 #x110 #xE59F5074) ; LDR R5, =0D400800h (SRAM scratch)
(starlet-sram-write32 #x114 #xE5851000) ; STR R1, [R5, #0x00] (SRAM[800h] = req_pa)
(starlet-sram-write32 #x118 #xE5902010) ; LDR R2, [R0, #0x10] (HW_TIMER)
(starlet-sram-write32 #x11C #xE2822002) ; ADD R2, R2, #2 (alarm = HW_TIMER + 2)
(starlet-sram-write32 #x120 #xE581203C) ; STR R2, [R1, #0x3C] (save alarm_val)
(starlet-sram-write32 #x124 #xE5802014) ; STR R2, [R0, #0x14] (HW_ALARM)
(starlet-sram-write32 #x128 #xE59F6060) ; LDR R6, =40000001h (IPC|TIMER)
(starlet-sram-write32 #x12C #xE580603C) ; STR R6, [R0, #0x3C] (HW_ARMIRQMASK)
(starlet-sram-write32 #x130 #xE3A06101) ; MOV R6, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x134 #xE5806038) ; STR R6, [R0, #0x38] (W1C HW_ARMIRQFLAG.IPC)
(starlet-sram-write32 #x138 #xE25EF004) ; SUBS PC, LR, #4
;; timer_irq at FFFF013Ch:
(starlet-sram-write32 #x13C #xE59F5048) ; LDR R5, =0D400800h (SRAM scratch)
(starlet-sram-write32 #x140 #xE5951000) ; LDR R1, [R5, #0x00] (req_pa)
(starlet-sram-write32 #x144 #xE5816018) ; STR R6, [R1, #0x18] (save timer_irq_flag)
(starlet-sram-write32 #x148 #xE591200C) ; LDR R2, [R1, #0x0C] (timer_irq_count)
(starlet-sram-write32 #x14C #xE2822001) ; ADD R2, R2, #1
(starlet-sram-write32 #x150 #xE581200C) ; STR R2, [R1, #0x0C]
(starlet-sram-write32 #x154 #xE3A06001) ; MOV R6, #0x01 (+hw-irq-timer+)
(starlet-sram-write32 #x158 #xE5806038) ; STR R6, [R0, #0x38] (W1C HW_ARMIRQFLAG.TIMER)
(starlet-sram-write32 #x15C #xE5912000) ; LDR R2, [R1, #0x00] (cmd)
(starlet-sram-write32 #x160 #xE59F602C) ; LDR R6, =A5A50000h
(starlet-sram-write32 #x164 #xE0222006) ; EOR R2, R2, R6 (status)
(starlet-sram-write32 #x168 #xE5812004) ; STR R2, [R1, #0x04] (save status)
(starlet-sram-write32 #x16C #xE5801008) ; STR R1, [R0, #0x08] (HW_IPC_ARMMSG = req_pa)
(starlet-sram-write32 #x170 #xE3A06015) ; MOV R6, #0x15 (IY1|Y1|X1)
(starlet-sram-write32 #x174 #xE580600C) ; STR R6, [R0, #0x0C] (HW_IPC_ARMCTRL)
(starlet-sram-write32 #x178 #xE25EF004) ; SUBS PC, LR, #4
;; Literal pool at FFFF0180h:
(starlet-sram-write32 #x180 #x0D800000) ; HW_BASE
(starlet-sram-write32 #x184 #x0D010000) ; NAND_BASE
(starlet-sram-write32 #x188 #xD0000040) ; NAND_CMD (EXEC|IRQ|RD|CMD=00h|LEN=64)
(starlet-sram-write32 #x18C #x0D400800) ; SRAM_SCRATCH
(starlet-sram-write32 #x190 #x00000001) ; IRQ_MASK (TIMER only until timer handler replies & acks IPC X1)
(starlet-sram-write32 #x194 #xA5A50000) ; STAT_MASK

;; Broadway external interrupt handler at physical 00000500h (runs in real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (lwz 12 4 11)                        ; status = [req_pa + 4]
    (stw 12 #x10 11)                     ; save status at 10004010h
    (li 9 1)
    (stw 9 #x14 11)                      ; done flag at 10004014h
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG (+hw-irq-ipc+)
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; Broadway main at physical 00004000h (EA 80004000h):
(write-ppc-words
 #x00004000
 (sys.gc::ppu-assemble
  '((lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
    (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
    (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
    (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = REQ_EA (D0004000h)
    (li 6 2) (stw 6 0 5)                ; cmd = 00000002h
    (li 6 -1) (stw 6 4 5)               ; status sentinel
    (li 6 0)
    (stw 6 #x08 5)                      ; nand_irq_seen = 0
    (stw 6 #x0C 5)                      ; timer_irq_count = 0
    (stw 6 #x10 5)                      ; status_irq = 0
    (stw 6 #x14 5)                      ; done = 0
    (stw 6 #x18 5)                      ; timer_irq_flag = 0
    (stw 6 #x1C 5)                      ; verify_ok = 0
    (lis 6 #x1000) (ori 6 6 #x4000)
    (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
    (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
    wait
    (lwz 7 #x14 5)
    (cmpwi 7 0)
    (beq wait)
    ;; Verify status == A5A50002h, nand[0] == 4E414E00h, otp0 == 11223344h,
    ;; gpio_in == 0000035Ah, timer_irq_count == 1.
    (lwz 7 #x10 5)
    (lis 9 #xA5A5) (ori 9 9 #x0002)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x100 5)
    (lis 9 #x4E41) (ori 9 9 #x4E00)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x20 5)
    (lis 9 #x1122) (ori 9 9 #x3344)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x38 5)
    (li 9 #x35A)
    (cmpw 7 9)
    (bne fail)
    (lwz 7 #x0C 5)
    (cmpwi 7 1)
    (bne fail)
    (lis 9 #x600D) (ori 9 9 #x0217)
    (stw 9 #x1C 5)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0217)
    (stw 9 #x1C 5)
    spin
    (b spin))
  #x80004000))

;; Seed deterministic clock and start Broadway at 80004000h.
(setq sys.gc::*now* 0)
(sys.gc::hw-write32 #x010 #x00000100)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80004000)

;; Step Starlet first so it enables IY1/HW_ARMIRQMASK, clears CPSR.I, and enters WFI.
(starlet-step 10)
(let ((halted-pre (arm-halted *starlet*)))
  ;; Run live dual-CPU interleaved execution (1024 PPC cycles >= 2 HW_TIMER ticks).
  (starlet-step-dual 1024 2)
  (format t "dual-ipc-hw: halted-pre ~D status ~8,'0X status-irq ~8,'0X done ~D verify ~8,'0X~%"
          halted-pre
          (sys.gc::gc-read32 #x10004004)
          (sys.gc::gc-read32 #x10004010)
          (sys.gc::gc-read32 #x10004014)
          (sys.gc::gc-read32 #x1000401C))
  (format t "hw-irqs: nand-seen ~8,'0X timer-flag ~8,'0X timer-cnt ~D alarm ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
          (sys.gc::gc-read32 #x10004008)
          (sys.gc::gc-read32 #x10004018)
          (sys.gc::gc-read32 #x1000400C)
          (sys.gc::gc-read32 #x1000403C)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "nand-w0-3: ~8,'0X ~8,'0X ~8,'0X ~8,'0X w15 ~8,'0X~%"
          (sys.gc::gc-read32 #x10004100)
          (sys.gc::gc-read32 #x10004104)
          (sys.gc::gc-read32 #x10004108)
          (sys.gc::gc-read32 #x1000410C)
          (sys.gc::gc-read32 #x1000413C))
  (format t "otp0-3: ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
          (sys.gc::gc-read32 #x10004020)
          (sys.gc::gc-read32 #x10004024)
          (sys.gc::gc-read32 #x10004028)
          (sys.gc::gc-read32 #x1000402C))
  (format t "gpio: out ~8,'0X dir ~8,'0X in ~8,'0X~%"
          (sys.gc::gc-read32 #x10004030)
          (sys.gc::gc-read32 #x10004034)
          (sys.gc::gc-read32 #x10004038))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
