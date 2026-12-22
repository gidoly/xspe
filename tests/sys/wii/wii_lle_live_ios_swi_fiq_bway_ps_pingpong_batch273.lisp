;;;; wii_lle_live_ios_swi_fiq_bway_ps_pingpong_batch273.lisp - Wii LLE Batch 273:
;;;; Live Dual-CPU Starlet Mini-IOS Multi-SWI Syscall Kernel (SWI #0x10/#0x20/#0x30) +
;;;; FIQ Banked R8..R12 Isolation (CPSR 0xD1 vs SVC 0x53) +
;;;; Broadway Paired-Singles Digest (ps_madds0, ps_merge01, ps_sum0, ps_abs, ps_res) +
;;;; 4-Round Live IPC Ping-Pong with SWI-Computed Key Involution.
;;;;
;;;;   Starlet ARM926EJ-S:
;;;;     - Disables Boot0 ROM overlay so high vectors FFFF0000h map straight to SRAM.
;;;;     - Installs vector table @ 000h..01Ch (Reset->200h, SVC->080h, IRQ->100h).
;;;;     - Loads SVC R8..R12 sentinels (5C080000h..5C0C0000h), switches to FIQ mode
;;;;       (MSR CPSR_c, #0xD1), loads banked FIQ R8..R12 (F1080000h..F10C0000h) and
;;;;       stores them to MEM1[5000h..5010h], then switches back to SVC (MSR CPSR_c, #0x53)
;;;;       and stores SVC R8..R12 to MEM1[5014h..5024h] proving full register isolation.
;;;;     - Exercises 3 IOS-style syscalls through SWI vector (FFFF0008h):
;;;;         SWI #0x10 (IOS_CreateMessageQueue): R0 = 1         -> 00000101h
;;;;         SWI #0x20 (IOS_SendMessage):        R0 = 12340000h -> 486E0273h
;;;;         SWI #0x30 (IOS_RecvMessage):        R0 = 00001000h -> A5A51273h
;;;;     - Enables IPC IRQ, releases Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT,
;;;;       and enters WFI loop to serve 4 live IPC rounds:
;;;;         Round 1: token_out = token_in ^ swi10_res (00000101h)
;;;;         Round 2: token_out = token_in ^ swi20_res (486E0273h)
;;;;         Round 3: token_out = token_in ^ swi30_res (A5A51273h)
;;;;         Round 4: token_out = token_in ^ (swi10 ^ swi20 ^ swi30) (EDCB1101h)
;;;;
;;;;   Broadway PPC32:
;;;;     - Enables MSR.FP|MSR.EE, HID2.LSQE|HID2.PSE, GQR0=0 (float32).
;;;;     - Computes Paired-Singles digest over ps_madds0, ps_merge01, ps_sum0, ps_abs,
;;;;       and ps_res -> 7F580000h.
;;;;     - Runs all 4 live IPC ping-pong rounds starting from ps_digest (7F580000h),
;;;;       verifying each SWI-keyed transform and final involution back to 7F580000h.
;;;;     - Verifies Starlet FIQ/SVC R8..R12 isolation and SWI telemetry on-CPU, and
;;;;       stamps verify = 600D0273h into MEM1[4010h].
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

;;; Shared MEM1 layout (Broadway EA = PA | 80000000h):
;;;   00004000h: IPC mailbox
;;;     +00h: reply_ptr      (LE, last HW_IPC_ARMMSG saved by Broadway #x500 handler)
;;;     +04h: ipc_done       (LE)
;;;     +08h: round_count    (LE)
;;;     +10h: verify         (BE, 600D0273h pass / DEAD0273h fail)
;;;     +14h: ps_digest      (BE, 7F580000h)
;;;     +18h: final_token    (BE, 7F580000h after 4-round involution)
;;;   00005000h: Starlet telemetry block (LE)
;;;     +00h..+10h: fiq_r8..fiq_r12  (F1080000h..F10C0000h)
;;;     +14h..+24h: svc_r8..svc_r12  (5C080000h..5C0C0000h)
;;;     +28h: swi10_res      (00000101h)
;;;     +2Ch: swi20_res      (486E0273h)
;;;     +30h: swi30_res      (A5A51273h)
;;;     +34h: swi_cnt        (3)
;;;     +38h: swi_last_num   (00000030h)
;;;     +3Ch: ipc_cnt        (4)
;;;     +40h: rst_post       (FFFFFFFFh)
;;;     +44h: ahbprot_pre    (00000000h)
;;;     +48h: ahbprot_post   (FFFFFFFFh)
;;;     +4Ch: ios_boot       (B0070273h)
;;;     +50h: fiq_cpsr       (low byte D1h)
;;;     +54h: svc_cpsr       (low byte 53h)
;;;   00006000h, 6040h, 6080h, 60C0h: IPC Round 1..4 structs (LE)
;;;     +00h: token_in  +04h: token_out  +08h: key  +0Ch: round
;;;   00007000h: Paired-Singles input/output buffer (BE float32)
;;;     +00h: f1 = (9.0f, -12.0f)   +08h: f2 = (2.0f, 3.0f)
;;;     +10h: f3 = (1.5f, -2.5f)    +18h: f4 = (2.0f, 4.0f)
;;;     +40h..+67h: ps_madds0, ps_merge01, ps_sum0, ps_abs, ps_res outputs

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear MEM1 mailbox (4000h), telemetry (5000h), IPC structs (6000h..60FFh), PS buf (7000h..707Fh).
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00004000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x00006000 (ash i 2)) 0))
(dotimes (i 32)
  (sys.gc::gc-write32 (+ #x00007000 (ash i 2)) 0))

;; Seed Paired-Singles float32 input vectors at MEM1[7000h..701Fh].
(write-ppc-words
 #x00007000
 '(#x41100000 #xC1400000   ; f1 = (9.0f, -12.0f)
   #x40000000 #x40400000   ; f2 = (2.0f,  3.0f)
   #x3FC00000 #xC0200000   ; f3 = (1.5f, -2.5f)
   #x40000000 #x40800000)) ; f4 = (2.0f,  4.0f)

;; Clear pending Starlet/PI IRQs, lock HW_AHBPROT = 0, and hold Broadway in reset.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)
(sys.gc::hw-write32 #x064 #x00000000)

;; 1. Install Starlet SRAM vector table (000h..01Ch).
(starlet-sram-write32 #x000 #xEA00007E) ; Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND   -> B .
(starlet-sram-write32 #x008 #xEA00001C) ; SVC   -> svc  (080h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT  -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; DABT  -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd  -> B .
(starlet-sram-write32 #x018 #xEA000038) ; IRQ   -> irq  (100h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ   -> B .

;; 2. Install Starlet Multi-SWI dispatcher @ SRAM 080h..0F3h:
;;    Dispatches SWI #0x10 (IOS_CreateMessageQueue), #0x20 (IOS_SendMessage),
;;    and #0x30 (IOS_RecvMessage), recording swi_cnt, swi_last_num, and results.
(let ((svc-words
       '(#xE51E4004 #xE3C444FF #xE5814038 #xE5913034 #xE2833001 #xE5813034 #xE3540010 #x0A000004
         #xE3540020 #x0A000005 #xE3540030 #x0A000007 #xE1B0F00E #xE2800C01 #xE5810028 #xE1B0F00E
         #xE59F2020 #xE0200002 #xE581002C #xE1B0F00E #xE59F2014 #xE0800002 #xE59F2010 #xE0200002
         #xE5810030 #xE1B0F00E #x5A5A0273 #x00000273 #xA5A50000))
      (off #x080))
  (dolist (w svc-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 3. Install Starlet straight-line IRQ handler @ SRAM 100h..19Bh (NO BL, preserves R8..R12):
;;    Serves 4 live IPC rounds, XOR-transforming token_in with the SWI-computed key for each round.
(let ((irq-words
       '(#xE59F708C #xE59F608C #xE5975038 #xE3150101 #x0A00001E #xE5974000 #xE5943000 #xE596203C
         #xE3520000 #x0A000009 #xE3520001 #x0A000009 #xE3520002 #x0A000009 #xE5965028 #xE596002C
         #xE0255000 #xE5960030 #xE0255000 #xEA000004 #xE5965028 #xEA000002 #xE596502C #xEA000000
         #xE5965030 #xE0233005 #xE5843004 #xE5845008 #xE2822001 #xE584200C #xE586203C #xE5874008
         #xE3A02015 #xE587200C #xE3A02101 #xE5872038 #xE25EF004 #x0D800000 #x00005000))
      (off #x100))
  (dolist (w irq-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 4. Install Starlet main @ SRAM 200h..313h:
;;    - Write ios_boot (B0070273h), load SVC R8..R12 (5C080000..5C0C0000).
;;    - Switch to FIQ mode (CPSR_c = D1h), load/store banked R8..R12 (F1080000..F10C0000).
;;    - Switch back to SVC mode (CPSR_c = 53h), store SVC R8..R12 (must remain 5C080000..5C0C0000).
;;    - Call SWI #0x10, SWI #0x20, SWI #0x30.
;;    - Enable IPC IRQ, release Broadway via HW_RESETS BEFORE unlocking HW_AHBPROT, enter WFI loop.
(let ((main-words
       '(#xE59F00D0 #xE59F10D0 #xE59FD0D0 #xE59F20D0 #xE581204C #xE59F80CC #xE59F90CC #xE59FA0CC
         #xE59FB0CC #xE59FC0CC #xE321F0D1 #xE10F2000 #xE5812050 #xE59F80C0 #xE59F90C0 #xE59FA0C0
         #xE59FB0C0 #xE59FC0C0 #xE5818000 #xE5819004 #xE581A008 #xE581B00C #xE581C010 #xE321F053
         #xE10F2000 #xE5812054 #xE5818014 #xE5819018 #xE581A01C #xE581B020 #xE581C024 #xE3A00001
         #xEF000010 #xE59F0084 #xEF000020 #xE3A00A01 #xEF000030 #xE59F003C #xE3A02010 #xE580200C
         #xE3A02101 #xE580203C #xE5902194 #xE3822020 #xE5802194 #xE5812040 #xE5903064 #xE5813044
         #xE3E02000 #xE5802064 #xE5903064 #xE5813048 #xEE070F90 #xEAFFFFFD #x0D800000 #x00005000
         #xFFFF0E00 #xB0070273 #x5C080000 #x5C090000 #x5C0A0000 #x5C0B0000 #x5C0C0000 #xF1080000
         #xF1090000 #xF10A0000 #xF10B0000 #xF10C0000 #x12340000))
      (off #x200))
  (dolist (w main-words)
    (starlet-sram-write32 off w)
    (setq off (+ off 4))))

;; 5. Broadway real-mode external interrupt handler @ physical 00000500h (MSR[DR]=0).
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

;; 6. Broadway main at physical 00010000h (EA 80010000h).
;;    Long-lived regs: r14=telem(80005000h), r15=mb(80004000h), r16=ps_buf(80007000h),
;;    r17=ipc_base(80006000h), r20=ps_digest, r21=running_token.
(write-ppc-words
 #x00010000
 (sys.gc::ppu-assemble
  '(;; Enable MSR.FP (0x2000) and MSR.EE (0x8000)
    (mfmsr 4) (ori 4 4 #xA000) (mtmsr 4)
    ;; Enable HID2.LSQE (0x80000000) | HID2.PSE (0x20000000) = 0xA0000000
    (lis 4 #xA000) (mtspr 920 4)
    ;; Configure GQR0 (SPR 912) = 0 (float32)
    (li 4 0) (mtspr 912 4)
    ;; Base pointers (r14..r17 survive #x500 handler)
    (lis 14 #x8000) (ori 14 14 #x5000)
    (lis 15 #x8000) (ori 15 15 #x4000)
    (lis 16 #x8000) (ori 16 16 #x7000)
    (lis 17 #x8000) (ori 17 17 #x6000)

    ;; === Paired-Singles Digest (ps_madds0, ps_merge01, ps_sum0, ps_abs, ps_res) ===
    (psq_l 1 #x00 16 0 0)                ; f1 = (9.0f, -12.0f)
    (psq_l 2 #x08 16 0 0)                ; f2 = (2.0f,  3.0f)
    (psq_l 3 #x10 16 0 0)                ; f3 = (1.5f, -2.5f)
    (psq_l 4 #x18 16 0 0)                ; f4 = (2.0f,  4.0f)
    (ps_madds0 5 1 3 2)                  ; (15.5f, -15.0f) = (41780000, C1700000)
    (psq_st 5 #x40 16 0 0)
    (ps_merge01 6 1 2)                   ; (9.0f, 3.0f)    = (41100000, 40400000)
    (psq_st 6 #x48 16 0 0)
    (ps_sum0 7 1 3 2)                    ; (12.0f, -2.5f)  = (41400000, C0200000)
    (psq_st 7 #x50 16 0 0)
    (ps_abs 8 3)                         ; (1.5f, 2.5f)    = (3FC00000, 40200000)
    (psq_st 8 #x58 16 0 0)
    (ps_res 9 4)                         ; (3EFFF800, 3E7FF800)
    (psq_st 9 #x60 16 0 0)

    ;; XOR digest over all 10 output words -> r20 (expected 7F580000h)
    (li 20 0)
    (lwz 4 #x40 16) (xor 20 20 4)
    (lwz 4 #x44 16) (xor 20 20 4)
    (lwz 4 #x48 16) (xor 20 20 4)
    (lwz 4 #x4C 16) (xor 20 20 4)
    (lwz 4 #x50 16) (xor 20 20 4)
    (lwz 4 #x54 16) (xor 20 20 4)
    (lwz 4 #x58 16) (xor 20 20 4)
    (lwz 4 #x5C 16) (xor 20 20 4)
    (lwz 4 #x60 16) (xor 20 20 4)
    (lwz 4 #x64 16) (xor 20 20 4)
    (stw 20 #x14 15)                     ; mb.ps_digest
    (lis 9 #x7F58) (cmpw 20 9) (bne fail)
    (mr 21 20)                           ; running_token = ps_digest

    ;; Clear PI_INTSR, enable +int-acr+ (0x4000), enable HW_PPCIRQMASK.IPC
    (lis 3 #xCC00) (ori 3 3 #x3000)
    (li 4 -1) (stw 4 0 3)
    (li 4 #x4000) (stw 4 4 3)
    (lis 3 #xCD00)
    (lis 4 #x4000) (stw 4 #x34 3)

    ;; === Round 1: token_in = 7F580000h @ 00006000h ===
    (li 8 #x00) (stwbrx 21 17 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6000) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r1
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r1)
    (lis 3 #xCD00)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6000) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 21 17 8)          ; running_token = tok1
    (lis 9 #x7F58) (ori 9 9 #x0101) (cmpw 21 9) (bne fail)

    ;; === Round 2: token_in = tok1 @ 00006040h ===
    (addi 18 17 #x40)
    (li 8 #x00) (stwbrx 21 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6040) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r2
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r2)
    (lis 3 #xCD00)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6040) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 21 18 8)          ; running_token = tok2
    (lis 9 #x3736) (ori 9 9 #x0372) (cmpw 21 9) (bne fail)

    ;; === Round 3: token_in = tok2 @ 00006080h ===
    (addi 18 17 #x80)
    (li 8 #x00) (stwbrx 21 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x6080) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r3
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r3)
    (lis 3 #xCD00)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x6080) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 21 18 8)          ; running_token = tok3
    (lis 9 #x9293) (ori 9 9 #x1101) (cmpw 21 9) (bne fail)

    ;; === Round 4: token_in = tok3 @ 000060C0h ===
    (addi 18 17 #xC0)
    (li 8 #x00) (stwbrx 21 18 8)
    (li 6 0) (li 8 #x04) (stwbrx 6 15 8)
    (lis 6 #x0000) (ori 6 6 #x60C0) (stw 6 0 3)
    (li 6 #x11) (stw 6 4 3)
    wait_r4
    (li 8 #x04) (lwbrx 7 15 8)
    (cmpwi 7 0) (beq wait_r4)
    (li 8 #x00) (lwbrx 7 15 8)
    (lis 9 #x0000) (ori 9 9 #x60C0) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 21 18 8)          ; running_token = tok4 (involution -> ps_digest)
    (stw 21 #x18 15)                     ; mb.final_token
    (cmpw 21 20) (bne fail)

    ;; === Verify Starlet FIQ/SVC R8..R12 isolation & SWI telemetry ===
    (li 8 #x00) (lwbrx 7 14 8) (lis 9 #xF108) (cmpw 7 9) (bne fail)
    (li 8 #x04) (lwbrx 7 14 8) (lis 9 #xF109) (cmpw 7 9) (bne fail)
    (li 8 #x08) (lwbrx 7 14 8) (lis 9 #xF10A) (cmpw 7 9) (bne fail)
    (li 8 #x0C) (lwbrx 7 14 8) (lis 9 #xF10B) (cmpw 7 9) (bne fail)
    (li 8 #x10) (lwbrx 7 14 8) (lis 9 #xF10C) (cmpw 7 9) (bne fail)
    (li 8 #x14) (lwbrx 7 14 8) (lis 9 #x5C08) (cmpw 7 9) (bne fail)
    (li 8 #x18) (lwbrx 7 14 8) (lis 9 #x5C09) (cmpw 7 9) (bne fail)
    (li 8 #x1C) (lwbrx 7 14 8) (lis 9 #x5C0A) (cmpw 7 9) (bne fail)
    (li 8 #x20) (lwbrx 7 14 8) (lis 9 #x5C0B) (cmpw 7 9) (bne fail)
    (li 8 #x24) (lwbrx 7 14 8) (lis 9 #x5C0C) (cmpw 7 9) (bne fail)
    (li 8 #x28) (lwbrx 7 14 8) (li 9 #x0101) (cmpw 7 9) (bne fail)
    (li 8 #x2C) (lwbrx 7 14 8) (lis 9 #x486E) (ori 9 9 #x0273) (cmpw 7 9) (bne fail)
    (li 8 #x30) (lwbrx 7 14 8) (lis 9 #xA5A5) (ori 9 9 #x1273) (cmpw 7 9) (bne fail)
    (li 8 #x34) (lwbrx 7 14 8) (cmpwi 7 3) (bne fail)
    (li 8 #x38) (lwbrx 7 14 8) (cmpwi 7 #x30) (bne fail)
    (li 8 #x3C) (lwbrx 7 14 8) (cmpwi 7 4) (bne fail)

    ;; Stamp pass verify = 600D0273h (BE) into MEM1[4010h]
    (lis 9 #x600D) (ori 9 9 #x0273)
    (stw 9 #x10 15)
    (b spin)
    fail
    (lis 9 #xDEAD) (ori 9 9 #x0273)
    (stw 9 #x10 15)
    spin
    (b spin))
  #x80010000))

;; 7. Run live dual-CPU execution.
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 49152 4)

(format t "ios-boot: marker ~8,'0X rst ~8,'0X ahb ~8,'0X->~8,'0X fiq-cpsr ~2,'0X svc-cpsr ~2,'0X~%"
        (mem1-read32-le #x0000504C)
        (mem1-read32-le #x00005040)
        (mem1-read32-le #x00005044)
        (mem1-read32-le #x00005048)
        (logand (mem1-read32-le #x00005050) #xFF)
        (logand (mem1-read32-le #x00005054) #xFF))
(format t "fiq-bank: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010))
(format t "svc-bank: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00005024))
(format t "swi: cnt ~D last ~2,'0X r10 ~8,'0X r20 ~8,'0X r30 ~8,'0X~%"
        (mem1-read32-le #x00005034)
        (mem1-read32-le #x00005038)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005030))
(format t "bway-ps: madds0 ~8,'0X,~8,'0X merge01 ~8,'0X,~8,'0X sum0 ~8,'0X,~8,'0X abs ~8,'0X,~8,'0X res ~8,'0X,~8,'0X digest ~8,'0X~%"
        (sys.gc::gc-read32 #x00007040)
        (sys.gc::gc-read32 #x00007044)
        (sys.gc::gc-read32 #x00007048)
        (sys.gc::gc-read32 #x0000704C)
        (sys.gc::gc-read32 #x00007050)
        (sys.gc::gc-read32 #x00007054)
        (sys.gc::gc-read32 #x00007058)
        (sys.gc::gc-read32 #x0000705C)
        (sys.gc::gc-read32 #x00007060)
        (sys.gc::gc-read32 #x00007064)
        (sys.gc::gc-read32 #x00004014))
(format t "ipc-rounds: r1 ~8,'0X r2 ~8,'0X r3 ~8,'0X r4 ~8,'0X final ~8,'0X~%"
        (mem1-read32-le #x00006004)
        (mem1-read32-le #x00006044)
        (mem1-read32-le #x00006084)
        (mem1-read32-le #x000060C4)
        (sys.gc::gc-read32 #x00004018))
(format t "ipc-summary: rounds ~D starlet-cnt ~D reply ~8,'0X verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00004008)
        (mem1-read32-le #x0000503C)
        (mem1-read32-le #x00004000)
        (sys.gc::gc-read32 #x00004010)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
