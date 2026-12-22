;;;; wii_lle_live_dualcpu_ipc_pingpong_cp15_timer_batch246.lisp - Wii LLE Batch 246:
;;;; Live Dual-CPU Multi-Round Hollywood IPC Ping-Pong (4 rounds Broadway <-> Starlet),
;;;; Starlet ARM926EJ-S CP15 ID & Maintenance Probe (MIDR/CTR/SCTLR/TTBR0/DACR + c7),
;;;; and Periodic HW_TIMER/HW_ALARM IRQs via starlet-step-dual.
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

;;; Shared MEM1 IPC mailbox (PA 00004000h, Starlet 00004000h, Broadway EA 80004000h):
;;;   +00h: cmd        (LE, Broadway -> Starlet: 1..4)
;;;   +04h: payload    (LE, Broadway -> Starlet: 11110246h..44440246h)
;;;   +08h: reply      (LE, Starlet -> Broadway: payload ^ A5A50000h)
;;;   +0Ch: round_cnt  (LE, Starlet increments: 1..4)
;;;   +10h: round_done (LE, cleared by Broadway before send, set to 1 by 0x500 IRQ)
;;;   +14h: last_cmd   (LE, Starlet echoes cmd)
;;;
;;; Result / CP15 / Reply Table (PA 00005000h, Starlet 00005000h, Broadway EA 80005000h):
;;;   +00h (5000h): cp15_midr  (LE, 41069265h)
;;;   +04h (5004h): cp15_ctr   (LE, 1D112152h)
;;;   +08h (5008h): cp15_sctlr (LE, 00002078h: HIVECS bit 13 + RAO bits 6:3)
;;;   +0Ch (500Ch): cp15_ttbr0 (LE, 00014000h)
;;;   +10h (5010h): cp15_dacr  (LE, 00000003h)
;;;   +14h (5014h): timer_cnt  (LE, 2)
;;;   +18h (5018h): alarm1     (LE, 00000102h)
;;;   +1Ch (501Ch): alarm2     (LE, 00000104h)
;;;   +20h (5020h): reply_1    (LE, B4B40246h)
;;;   +24h (5024h): reply_2    (LE, 87870246h)
;;;   +28h (5028h): reply_3    (LE, 96960246h)
;;;   +2Ch (502Ch): reply_4    (LE, E1E10246h)
;;;   +30h (5030h): verify     (BE, 600D0246h on pass, DEAD0246h on fail)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared MEM1 IPC mailbox (00004000h) and result table (00005000h).
(dotimes (i 8)
  (sys.gc::gc-write32 (+ #x00004000 (* i 4)) 0))
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet CP15 probe finishes.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), straight-line IRQ handler (080h..10Ch), and main (200h..2A8h).
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000018) ; 018: IRQ -> irq (080h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; 01C: FIQ -> B .

;; IRQ handler (080h..104h): straight-line, NO BL so LR_irq is never clobbered; preserves R0 and R9.
(starlet-sram-write32 #x080 #xE59FA080) ; 080: LDR R10, =0D800000h (108h)
(starlet-sram-write32 #x084 #xE59A4038) ; 084: LDR R4, [R10, #0x38] ; HW_ARMIRQFLAG
(starlet-sram-write32 #x088 #xE3140001) ; 088: TST R4, #1 ; +hw-irq-timer+?
(starlet-sram-write32 #x08C #x1A00000F) ; 08C: BNE timer_irq (0D0h)
;; IPC IRQ (090h..0CCh): read mailbox from HW_IPC_PPCMSG, XOR payload ^ A5A50000h, round_cnt++, reply
(starlet-sram-write32 #x090 #xE59A8000) ; 090: LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x094 #xE5982000) ; 094: LDR R2, [R8, #0x00] ; cmd
(starlet-sram-write32 #x098 #xE5882014) ; 098: STR R2, [R8, #0x14] ; last_cmd
(starlet-sram-write32 #x09C #xE5982004) ; 09C: LDR R2, [R8, #0x04] ; payload
(starlet-sram-write32 #x0A0 #xE59F3064) ; 0A0: LDR R3, =A5A50000h (10Ch)
(starlet-sram-write32 #x0A4 #xE0222003) ; 0A4: EOR R2, R2, R3 ; reply = payload ^ A5A50000h
(starlet-sram-write32 #x0A8 #xE5882008) ; 0A8: STR R2, [R8, #0x08] ; reply
(starlet-sram-write32 #x0AC #xE598200C) ; 0AC: LDR R2, [R8, #0x0C] ; round_cnt
(starlet-sram-write32 #x0B0 #xE2822001) ; 0B0: ADD R2, R2, #1 ; round_cnt++
(starlet-sram-write32 #x0B4 #xE588200C) ; 0B4: STR R2, [R8, #0x0C] ; save round_cnt
(starlet-sram-write32 #x0B8 #xE58A8008) ; 0B8: STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0BC #xE3A04015) ; 0BC: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0C0 #xE58A400C) ; 0C0: STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x0C4 #xE3A04101) ; 0C4: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x0C8 #xE58A4038) ; 0C8: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x0CC #xE25EF004) ; 0CC: SUBS PC, LR, #4
;; Timer IRQ (0D0h..104h): two periodic HW_ALARM ticks, then disarm
(starlet-sram-write32 #x0D0 #xE5992014) ; 0D0: LDR R2, [R9, #0x14] ; timer_cnt (5014h)
(starlet-sram-write32 #x0D4 #xE2822001) ; 0D4: ADD R2, R2, #1 ; timer_cnt++
(starlet-sram-write32 #x0D8 #xE5892014) ; 0D8: STR R2, [R9, #0x14] ; save timer_cnt
(starlet-sram-write32 #x0DC #xE3A04001) ; 0DC: MOV R4, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x0E0 #xE58A4038) ; 0E0: STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.TIMER
(starlet-sram-write32 #x0E4 #xE3520002) ; 0E4: CMP R2, #2 ; 2 ticks reached?
(starlet-sram-write32 #x0E8 #xAA000003) ; 0E8: BGE timer_done (0FCh)
(starlet-sram-write32 #x0EC #xE59A4010) ; 0EC: LDR R4, [R10, #0x10] ; HW_TIMER
(starlet-sram-write32 #x0F0 #xE2844002) ; 0F0: ADD R4, R4, #2 ; alarm2 = HW_TIMER + 2
(starlet-sram-write32 #x0F4 #xE589401C) ; 0F4: STR R4, [R9, #0x1C] ; save alarm2 (501Ch)
(starlet-sram-write32 #x0F8 #xEA000000) ; 0F8: B timer_set_alarm (100h)
(starlet-sram-write32 #x0FC #xE3A04000) ; 0FC: MOV R4, #0 ; disarm HW_ALARM
(starlet-sram-write32 #x100 #xE58A4014) ; 100: STR R4, [R10, #0x14] ; HW_ALARM
(starlet-sram-write32 #x104 #xE25EF004) ; 104: SUBS PC, LR, #4
;; IRQ literal pool (108h..10Ch)
(starlet-sram-write32 #x108 #x0D800000) ; 108: LIT hw_base
(starlet-sram-write32 #x10C #xA5A50000) ; 10C: LIT xor_mask

;; Main entry (200h..298h): Starlet ARM926EJ-S CP15 ID/maintenance probe + timer + release Broadway
(starlet-sram-write32 #x200 #xE59F0098) ; 200: LDR R0, =0D800000h (2A0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F9090) ; 20C: LDR R9, =00005000h (2A4h) ; result table
;; CP15 ID & Register Probe
(starlet-sram-write32 #x210 #xEE101F10) ; 210: MRC p15, 0, R1, c0, c0, 0 ; MIDR
(starlet-sram-write32 #x214 #xE5891000) ; 214: STR R1, [R9, #0x00] ; cp15_midr
(starlet-sram-write32 #x218 #xEE102F30) ; 218: MRC p15, 0, R2, c0, c0, 1 ; CTR
(starlet-sram-write32 #x21C #xE5892004) ; 21C: STR R2, [R9, #0x04] ; cp15_ctr
(starlet-sram-write32 #x220 #xEE113F10) ; 220: MRC p15, 0, R3, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x224 #xE5893008) ; 224: STR R3, [R9, #0x08] ; cp15_sctlr
(starlet-sram-write32 #x228 #xE59F4078) ; 228: LDR R4, =00014000h (2A8h) ; TTBR0 (16 KiB aligned)
(starlet-sram-write32 #x22C #xEE024F10) ; 22C: MCR p15, 0, R4, c2, c0, 0 ; write TTBR0
(starlet-sram-write32 #x230 #xEE125F10) ; 230: MRC p15, 0, R5, c2, c0, 0 ; read back TTBR0
(starlet-sram-write32 #x234 #xE589500C) ; 234: STR R5, [R9, #0x0C] ; cp15_ttbr0
(starlet-sram-write32 #x238 #xE3A04003) ; 238: MOV R4, #3 ; DACR domain 0
(starlet-sram-write32 #x23C #xEE034F10) ; 23C: MCR p15, 0, R4, c3, c0, 0 ; write DACR
(starlet-sram-write32 #x240 #xEE135F10) ; 240: MRC p15, 0, R5, c3, c0, 0 ; read back DACR
(starlet-sram-write32 #x244 #xE5895010) ; 244: STR R5, [R9, #0x10] ; cp15_dacr
;; CP15 c7 Cache & Write-Buffer Maintenance Ops
(starlet-sram-write32 #x248 #xE3A04000) ; 248: MOV R4, #0
(starlet-sram-write32 #x24C #xEE074F15) ; 24C: MCR p15, 0, R4, c7, c5, 0 ; ICIALLU
(starlet-sram-write32 #x250 #xEE074F16) ; 250: MCR p15, 0, R4, c7, c6, 0 ; DCIALL
(starlet-sram-write32 #x254 #xEE074F9A) ; 254: MCR p15, 0, R4, c7, c10, 4 ; Drain Write Buffer
;; Seed HW_TIMER = 0x100, arm HW_ALARM = HW_TIMER + 2 (0x102)
(starlet-sram-write32 #x258 #xE3A02C01) ; 258: MOV R2, #0x100
(starlet-sram-write32 #x25C #xE5802010) ; 25C: STR R2, [R0, #0x10] ; HW_TIMER = 0x100
(starlet-sram-write32 #x260 #xE5902010) ; 260: LDR R2, [R0, #0x10] ; read HW_TIMER
(starlet-sram-write32 #x264 #xE2822002) ; 264: ADD R2, R2, #2 ; alarm1 = HW_TIMER + 2
(starlet-sram-write32 #x268 #xE5892018) ; 268: STR R2, [R9, #0x18] ; save alarm1 (5018h)
(starlet-sram-write32 #x26C #xE5802014) ; 26C: STR R2, [R0, #0x14] ; HW_ALARM
;; Enable Hollywood IPC (bit 30) + Timer (bit 0) IRQs, release Broadway, enable Starlet IRQ
(starlet-sram-write32 #x270 #xE3A02010) ; 270: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x274 #xE580200C) ; 274: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x278 #xE3A02101) ; 278: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x27C #xE3822001) ; 27C: ORR R2, R2, #1 ; | +hw-irq-timer+
(starlet-sram-write32 #x280 #xE580203C) ; 280: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x284 #xE3E02000) ; 284: MVN R2, #0 ; FFFFFFFFh
(starlet-sram-write32 #x288 #xE5802194) ; 288: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x28C #xE321F053) ; 28C: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
;; WFI loop (290h..298h)
(starlet-sram-write32 #x290 #xE3A02000) ; 290: MOV R2, #0
(starlet-sram-write32 #x294 #xEE072F90) ; 294: MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x298 #xEAFFFFFC) ; 298: B wfi_loop (290h)
;; Main literal pool (2A0h..2A8h)
(starlet-sram-write32 #x2A0 #x0D800000) ; 2A0: LIT hw_base
(starlet-sram-write32 #x2A4 #x00005000) ; 2A4: LIT res_mem1
(starlet-sram-write32 #x2A8 #x00014000) ; 2A8: LIT ttbr0_val

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
;; Uses only r8..r13 so main loop state in r3..r7 / r14..r16 is never clobbered.
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00004000h)
    (li 8 #x08)
    (lwbrx 13 11 8)                      ; reply = payload ^ A5A50000h (LE->BE)
    (li 8 #x0C)
    (lwbrx 12 11 8)                      ; round_cnt (1..4)
    (addi 8 12 -1)                       ; idx = round_cnt - 1
    (add 8 8 8)                          ; idx * 2
    (add 8 8 8)                          ; idx * 4
    (addi 8 8 #x20)                      ; offset 0x20..0x2C
    (li 12 #x5000)                       ; PA 00005000h (real mode)
    (stwbrx 13 12 8)                     ; result[0x20 + idx*4] = reply (LE)
    (li 9 1)
    (li 8 #x10)
    (stwbrx 9 11 8)                      ; mailbox[0x10] = round_done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (W1C Y1, keep IY1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
;; Keeps loop state in r3..r7 and r14..r16; r8..r13 belong to the 0x500 IRQ handler.
(let ((prog
       '((lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         (lis 5 #x8000) (ori 5 5 #x4000)     ; r5 = MB_EA (80004000h, IPC mailbox)
         (lis 14 #x8000) (ori 14 14 #x5000)  ; r14 = RES_EA (80005000h, result table)
         (li 15 1)                           ; r15 = cmd (1..4)
         (lis 16 #x1111) (ori 16 16 #x0246)  ; r16 = payload (11110246h..44440246h)
         round_loop
         (li 4 0) (li 6 #x10)
         (stwbrx 4 5 6)                      ; round_done = 0
         (li 6 #x00) (stwbrx 15 5 6)         ; mailbox.cmd = r15
         (li 6 #x04) (stwbrx 16 5 6)         ; mailbox.payload = r16
         (lis 6 #x0000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_round
         (li 6 #x10) (lwbrx 7 5 6)
         (cmpwi 7 0)
         (beq wait_round)
         (addi 15 15 1)                      ; cmd++
         (lis 4 #x1111) (add 16 16 4)        ; payload += 11110000h
         (cmpwi 15 5)
         (blt round_loop)
         wait_timer
         (li 6 #x14) (lwbrx 7 14 6)
         (cmpwi 7 2)
         (blt wait_timer)
         ;; Verify Starlet CP15 registers (MIDR, CTR, SCTLR, TTBR0, DACR)
         (li 6 #x00) (lwbrx 7 14 6)
         (lis 4 #x4106) (ori 4 4 #x9265)
         (cmpw 7 4) (bne fail)               ; cp15_midr == 41069265h
         (li 6 #x04) (lwbrx 7 14 6)
         (lis 4 #x1D11) (ori 4 4 #x2152)
         (cmpw 7 4) (bne fail)               ; cp15_ctr == 1D112152h
         (li 6 #x08) (lwbrx 7 14 6)
         (lis 4 #x0000) (ori 4 4 #x2078)
         (cmpw 7 4) (bne fail)               ; cp15_sctlr == 00002078h
         (li 6 #x0C) (lwbrx 7 14 6)
         (lis 4 #x0001) (ori 4 4 #x4000)
         (cmpw 7 4) (bne fail)               ; cp15_ttbr0 == 00014000h
         (li 6 #x10) (lwbrx 7 14 6)
         (cmpwi 7 3) (bne fail)              ; cp15_dacr == 00000003h
         ;; Verify periodic timer alarms
         (li 6 #x14) (lwbrx 7 14 6)
         (cmpwi 7 2) (bne fail)              ; timer_cnt == 2
         (li 6 #x18) (lwbrx 7 14 6)
         (lis 4 #x0000) (ori 4 4 #x0102)
         (cmpw 7 4) (bne fail)               ; alarm1 == 00000102h
         (li 6 #x1C) (lwbrx 7 14 6)
         (lis 4 #x0000) (ori 4 4 #x0104)
         (cmpw 7 4) (bne fail)               ; alarm2 == 00000104h
         ;; Verify round_cnt == 4, last_cmd == 4, and all 4 transformed IPC replies
         (li 6 #x0C) (lwbrx 7 5 6)
         (cmpwi 7 4) (bne fail)              ; round_cnt == 4
         (li 6 #x14) (lwbrx 7 5 6)
         (cmpwi 7 4) (bne fail)              ; last_cmd == 4
         (li 6 #x20) (lwbrx 7 14 6)
         (lis 4 #xB4B4) (ori 4 4 #x0246)
         (cmpw 7 4) (bne fail)               ; reply_1 == B4B40246h
         (li 6 #x24) (lwbrx 7 14 6)
         (lis 4 #x8787) (ori 4 4 #x0246)
         (cmpw 7 4) (bne fail)               ; reply_2 == 87870246h
         (li 6 #x28) (lwbrx 7 14 6)
         (lis 4 #x9696) (ori 4 4 #x0246)
         (cmpw 7 4) (bne fail)               ; reply_3 == 96960246h
         (li 6 #x2C) (lwbrx 7 14 6)
         (lis 4 #xE1E1) (ori 4 4 #x0246)
         (cmpw 7 4) (bne fail)               ; reply_4 == E1E10246h
         (lis 4 #x600D) (ori 4 4 #x0246)
         (stw 4 #x30 14)
         (b spin)
         fail
         (lis 4 #xDEAD) (ori 4 4 #x0246)
         (stw 4 #x30 14)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2560 4)

(format t "cp15: midr ~8,'0X ctr ~8,'0X sctlr ~8,'0X ttbr0 ~8,'0X dacr ~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010))
(format t "timer: cnt ~D alarm1 ~8,'0X alarm2 ~8,'0X~%"
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C))
(format t "ipc-rounds: cnt ~D last-cmd ~D r1 ~8,'0X r2 ~8,'0X r3 ~8,'0X r4 ~8,'0X~%"
        (mem1-read32-le #x0000400C)
        (mem1-read32-le #x00004014)
        (mem1-read32-le #x00005020)
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x00005028)
        (mem1-read32-le #x0000502C))
(format t "verify: ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
