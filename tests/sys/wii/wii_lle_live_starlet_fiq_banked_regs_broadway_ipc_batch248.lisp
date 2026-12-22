;;;; wii_lle_live_starlet_fiq_banked_regs_broadway_ipc_batch248.lisp - Wii LLE Batch 248:
;;;; Live Dual-CPU Starlet FIQ Banked Registers R8_fiq..R12_fiq Isolation (#xFFFF001C),
;;;; IRQ Banked SP_irq/LR_irq, Mode Banking + Broadway Hollywood IPC Handshake & On-CPU Verify.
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

;;; Shared MEM1 mailbox layout (PA 00005000h, Starlet PA 00005000h, Broadway EA 80005000h):
;;;   +00h: fiq_cnt         (00000001h)
;;;   +04h: fiq_r8          (F8F80248h)
;;;   +08h: fiq_r12         (FCFC0248h)
;;;   +0Ch: svc_r8          (11110248h)
;;;   +10h: svc_r9          (22220248h)
;;;   +14h: svc_r10         (33330248h)
;;;   +18h: svc_r11         (44440248h)
;;;   +1Ch: svc_r12         (55550248h)
;;;   +20h: fiq_spsr        (low byte 93h: SVC, I=1, F=0)
;;;   +24h: ack_status      (A5A50248h)
;;;   +28h: done            (00000001h)
;;;   +2Ch: status_irq      (A5A50248h)
;;;   +30h: verify_ok (BE)  (600D0248h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared mailbox words in MEM1.
(dotimes (i 16)
  (sys.gc::gc-write32 (+ #x00005000 (* i 4)) 0))

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet finishes FIQ test.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), IRQ (0E0h), FIQ (120h), and main entry (200h).
;; Vectors (000h..01Ch)
(starlet-sram-write32 #x000 #xEA00007E) ; 000: Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; 004: UND -> B .
(starlet-sram-write32 #x008 #xEAFFFFFE) ; 008: SVC -> B .
(starlet-sram-write32 #x00C #xEAFFFFFE) ; 00C: PABT -> B .
(starlet-sram-write32 #x010 #xEAFFFFFE) ; 010: DABT -> B .
(starlet-sram-write32 #x014 #xEAFFFFFE) ; 014: rsvd -> B .
(starlet-sram-write32 #x018 #xEA000030) ; 018: IRQ -> irq (0E0h)
(starlet-sram-write32 #x01C #xEA00003F) ; 01C: FIQ -> fiq (120h)

;; IRQ handler (0E0h, straight-line, NO BL, NEVER clobbers LR_irq)
(starlet-sram-write32 #x0E0 #xE59F0028) ; 0E0: LDR R0, =0D800000h (110h)
(starlet-sram-write32 #x0E4 #xE59F1028) ; 0E4: LDR R1, =00005000h (114h)
(starlet-sram-write32 #x0E8 #xE5903000) ; 0E8: LDR R3, [R0, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x0EC #xE59F2024) ; 0EC: LDR R2, =A5A50248h (118h)
(starlet-sram-write32 #x0F0 #xE5812024) ; 0F0: STR R2, [R1, #0x24] ; ack_status
(starlet-sram-write32 #x0F4 #xE5803008) ; 0F4: STR R3, [R0, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x0F8 #xE3A04015) ; 0F8: MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x0FC #xE580400C) ; 0FC: STR R4, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x100 #xE3A04101) ; 100: MOV R4, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x104 #xE5804038) ; 104: STR R4, [R0, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x108 #xE25EF004) ; 108: SUBS PC, LR, #4
(starlet-sram-write32 #x10C #xE1A00000) ; 10C: NOP
(starlet-sram-write32 #x110 #x0D800000) ; 110: LIT hw_base
(starlet-sram-write32 #x114 #x00005000) ; 114: LIT mb_pa
(starlet-sram-write32 #x118 #xA5A50248) ; 118: LIT ack_status

;; FIQ handler (120h, straight-line, NO BL, overwrites banked R8_fiq..R12_fiq)
(starlet-sram-write32 #x120 #xE59F0048) ; 120: LDR R0, =0D800000h (170h)
(starlet-sram-write32 #x124 #xE59F1048) ; 124: LDR R1, =00005000h (174h)
(starlet-sram-write32 #x128 #xE59F8048) ; 128: LDR R8, =F8F80248h (178h)
(starlet-sram-write32 #x12C #xE59F9048) ; 12C: LDR R9, =F9F90248h (17Ch)
(starlet-sram-write32 #x130 #xE59FA048) ; 130: LDR R10, =FAFA0248h (180h)
(starlet-sram-write32 #x134 #xE59FB048) ; 134: LDR R11, =FBFB0248h (184h)
(starlet-sram-write32 #x138 #xE59FC048) ; 138: LDR R12, =FCFC0248h (188h)
(starlet-sram-write32 #x13C #xE5818004) ; 13C: STR R8, [R1, #0x04] ; fiq_r8
(starlet-sram-write32 #x140 #xE581C008) ; 140: STR R12, [R1, #0x08] ; fiq_r12
(starlet-sram-write32 #x144 #xE14F2000) ; 144: MRS R2, SPSR
(starlet-sram-write32 #x148 #xE5812020) ; 148: STR R2, [R1, #0x20] ; fiq_spsr
(starlet-sram-write32 #x14C #xE3A02001) ; 14C: MOV R2, #1
(starlet-sram-write32 #x150 #xE5812000) ; 150: STR R2, [R1, #0x00] ; fiq_cnt = 1
(starlet-sram-write32 #x154 #xE3A04001) ; 154: MOV R4, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x158 #xE5804038) ; 158: STR R4, [R0, #0x38] ; W1C HW_ARMIRQFLAG.TIMER
(starlet-sram-write32 #x15C #xE3A04000) ; 15C: MOV R4, #0
(starlet-sram-write32 #x160 #xE5804014) ; 160: STR R4, [R0, #0x14] ; HW_ALARM = 0
(starlet-sram-write32 #x164 #xE5804040) ; 164: STR R4, [R0, #0x40] ; HW_ARMFIQMASK = 0
(starlet-sram-write32 #x168 #xE25EF004) ; 168: SUBS PC, LR, #4
(starlet-sram-write32 #x16C #xE1A00000) ; 16C: NOP
(starlet-sram-write32 #x170 #x0D800000) ; 170: LIT hw_base
(starlet-sram-write32 #x174 #x00005000) ; 174: LIT mb_pa
(starlet-sram-write32 #x178 #xF8F80248) ; 178: LIT fiq_r8_val
(starlet-sram-write32 #x17C #xF9F90248) ; 17C: LIT fiq_r9_val
(starlet-sram-write32 #x180 #xFAFA0248) ; 180: LIT fiq_r10_val
(starlet-sram-write32 #x184 #xFBFB0248) ; 184: LIT fiq_r11_val
(starlet-sram-write32 #x188 #xFCFC0248) ; 188: LIT fiq_r12_val

;; Main entry (200h)
(starlet-sram-write32 #x200 #xE59F00B8) ; 200: LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; 204: MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; 208: STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE321F0D2) ; 20C: MSR CPSR_c, #0xD2 (IRQ mode, I=1, F=1)
(starlet-sram-write32 #x210 #xE59FD0AC) ; 210: LDR SP, =FFFF0C00h (2C4h) ; SP_irq
(starlet-sram-write32 #x214 #xE321F0D3) ; 214: MSR CPSR_c, #0xD3 (SVC mode, I=1, F=1)
(starlet-sram-write32 #x218 #xE59FD0A8) ; 218: LDR SP, =FFFF0E00h (2C8h) ; SP_svc
(starlet-sram-write32 #x21C #xE59F10A8) ; 21C: LDR R1, =00005000h (2CCh) ; mb_pa
;; Load distinct SVC sentinel values into R8..R12
(starlet-sram-write32 #x220 #xE59F80A8) ; 220: LDR R8, =11110248h (2D0h)
(starlet-sram-write32 #x224 #xE59F90A8) ; 224: LDR R9, =22220248h (2D4h)
(starlet-sram-write32 #x228 #xE59FA0A8) ; 228: LDR R10, =33330248h (2D8h)
(starlet-sram-write32 #x22C #xE59FB0A8) ; 22C: LDR R11, =44440248h (2DCh)
(starlet-sram-write32 #x230 #xE59FC0A8) ; 230: LDR R12, =55550248h (2E0h)
;; Arm Hollywood HW_ALARM = HW_TIMER + 2 and route Timer -> FIQ
(starlet-sram-write32 #x234 #xE3A02C01) ; 234: MOV R2, #0x100
(starlet-sram-write32 #x238 #xE5802010) ; 238: STR R2, [R0, #0x10] ; HW_TIMER = 0x100
(starlet-sram-write32 #x23C #xE5902010) ; 23C: LDR R2, [R0, #0x10] ; read HW_TIMER
(starlet-sram-write32 #x240 #xE2822002) ; 240: ADD R2, R2, #2 ; alarm = HW_TIMER + 2
(starlet-sram-write32 #x244 #xE5802014) ; 244: STR R2, [R0, #0x14] ; HW_ALARM
(starlet-sram-write32 #x248 #xE3A02001) ; 248: MOV R2, #1 ; +hw-irq-timer+
(starlet-sram-write32 #x24C #xE5802040) ; 24C: STR R2, [R0, #0x40] ; HW_ARMFIQMASK = TIMER
(starlet-sram-write32 #x250 #xE328F000) ; 250: MSR CPSR_f, #0 ; clear NZCV
(starlet-sram-write32 #x254 #xE321F093) ; 254: MSR CPSR_c, #0x93 (SVC, I=1, F=0)
(starlet-sram-write32 #x258 #xE5912000) ; 258: wait_fiq: LDR R2, [R1, #0x00] ; fiq_cnt
(starlet-sram-write32 #x25C #xE3520000) ; 25C: CMP R2, #0
(starlet-sram-write32 #x260 #x0AFFFFFC) ; 260: BEQ wait_fiq (258h)
(starlet-sram-write32 #x264 #xE321F0D3) ; 264: MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
;; Store preserved SVC R8..R12 to MEM1 for verification
(starlet-sram-write32 #x268 #xE581800C) ; 268: STR R8, [R1, #0x0C] ; svc_r8
(starlet-sram-write32 #x26C #xE5819010) ; 26C: STR R9, [R1, #0x10] ; svc_r9
(starlet-sram-write32 #x270 #xE581A014) ; 270: STR R10, [R1, #0x14] ; svc_r10
(starlet-sram-write32 #x274 #xE581B018) ; 274: STR R11, [R1, #0x18] ; svc_r11
(starlet-sram-write32 #x278 #xE581C01C) ; 278: STR R12, [R1, #0x1C] ; svc_r12
;; Enable Hollywood IPC IRQ, release Broadway, unmask IRQ, and wait in WFI
(starlet-sram-write32 #x27C #xE3A02010) ; 27C: MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x280 #xE580200C) ; 280: STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x284 #xE3A02101) ; 284: MOV R2, #0x40000000 ; +hw-irq-ipc+
(starlet-sram-write32 #x288 #xE580203C) ; 288: STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x28C #xE3E02000) ; 28C: MVN R2, #0 (FFFFFFFFh)
(starlet-sram-write32 #x290 #xE5802194) ; 290: STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x294 #xE321F053) ; 294: MSR CPSR_c, #0x53 (SVC, I=0, F=1)
(starlet-sram-write32 #x298 #xE3A02000) ; 298: MOV R2, #0
(starlet-sram-write32 #x29C #xEE070F90) ; 29C: wfi_loop: MCR p15, 0, R0, c7, c0, 4 ; WFI
(starlet-sram-write32 #x2A0 #xEAFFFFFD) ; 2A0: B wfi_loop (29Ch)
;; Literal pool (2C0h)
(starlet-sram-write32 #x2C0 #x0D800000) ; 2C0: LIT hw_base
(starlet-sram-write32 #x2C4 #xFFFF0C00) ; 2C4: LIT sp_irq
(starlet-sram-write32 #x2C8 #xFFFF0E00) ; 2C8: LIT sp_svc
(starlet-sram-write32 #x2CC #x00005000) ; 2CC: LIT mb_pa
(starlet-sram-write32 #x2D0 #x11110248) ; 2D0: LIT svc_r8_val
(starlet-sram-write32 #x2D4 #x22220248) ; 2D4: LIT svc_r9_val
(starlet-sram-write32 #x2D8 #x33330248) ; 2D8: LIT svc_r10_val
(starlet-sram-write32 #x2DC #x44440248) ; 2DC: LIT svc_r11_val
(starlet-sram-write32 #x2E0 #x55550248) ; 2E0: LIT svc_r12_val

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (00005000h)
    (li 8 #x24)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50248h
    (li 8 #x2C) (stwbrx 12 11 8)         ; status_irq = A5A50248h
    (li 9 1)
    (li 8 #x28) (stwbrx 9 11 8)          ; done = 1
    (li 9 #x14)
    (stw 9 #x04 10)                      ; HW_IPC_PPCCTRL = IY1|Y1 (ack Y1)
    (lis 9 #x4000)
    (stw 9 #x30 10)                      ; W1C HW_PPCIRQFLAG.IPC
    (lis 10 #x0C00) (ori 10 10 #x3000)
    (li 9 #x4000)
    (stw 9 0 10)                         ; W1C PI_INTSR (+int-acr+)
    (rfi))
  #x500))

;; 3. Broadway main at physical 00010000h (EA 80010000h):
(let ((prog
       '((lis 3 #xCC00) (ori 3 3 #x3000)
         (li 4 -1) (stw 4 0 3)               ; clear PI_INTSR
         (li 4 #x4000) (stw 4 4 3)           ; PI_INTMR = +int-acr+
         (lis 3 #xCD00)
         (lis 4 #x4000) (stw 4 #x34 3)       ; HW_PPCIRQMASK = +hw-irq-ipc+
         (mfmsr 4) (ori 4 4 #x8000) (mtmsr 4) ; MSR[EE] = 1
         (lis 5 #x8000) (ori 5 5 #x5000)     ; r5 = MB_EA (80005000h)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x0000) (ori 6 6 #x5000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 00005000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ack
         (li 8 #x28) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ack)
         ;; Reload base reg after 0x500 interrupt handler
         (lis 5 #x8000) (ori 5 5 #x5000)     ; r5 = MB_EA (80005000h)
         ;; Verify FIQ count, banked R8_fiq/R12_fiq, all 5 preserved SVC R8..R12, and IPC ACK
         (li 8 #x00) (lwbrx 7 5 8)
         (cmpwi 7 1) (bne fail)              ; fiq_cnt == 1
         (li 8 #x04) (lwbrx 7 5 8)
         (lis 9 #xF8F8) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; fiq_r8 == F8F80248h
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #xFCFC) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; fiq_r12 == FCFC0248h
         (li 8 #x0C) (lwbrx 7 5 8)
         (lis 9 #x1111) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; svc_r8 == 11110248h
         (li 8 #x10) (lwbrx 7 5 8)
         (lis 9 #x2222) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; svc_r9 == 22220248h
         (li 8 #x14) (lwbrx 7 5 8)
         (lis 9 #x3333) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; svc_r10 == 33330248h
         (li 8 #x18) (lwbrx 7 5 8)
         (lis 9 #x4444) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; svc_r11 == 44440248h
         (li 8 #x1C) (lwbrx 7 5 8)
         (lis 9 #x5555) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; svc_r12 == 55550248h
         (li 8 #x20) (lwbrx 7 5 8)
         (andi. 7 7 #xFF)
         (cmpwi 7 #x93) (bne fail)           ; fiq_spsr low byte == 93h (SVC, I=1, F=0)
         (li 8 #x2C) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0248)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50248h
         (lis 9 #x600D) (ori 9 9 #x0248)
         (stw 9 #x30 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0248)
         (stw 9 #x30 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(format t "fiq: cnt ~D r8 ~8,'0X r12 ~8,'0X spsr ~8,'0X fiqmask ~8,'0X~%"
        (mem1-read32-le #x00005000)
        (mem1-read32-le #x00005004)
        (mem1-read32-le #x00005008)
        (logand (mem1-read32-le #x00005020) #xFF)
        (sys.gc::hw-read32 #x040))
(format t "svc: r8 ~8,'0X r9 ~8,'0X r10 ~8,'0X r11 ~8,'0X r12 ~8,'0X~%"
        (mem1-read32-le #x0000500C)
        (mem1-read32-le #x00005010)
        (mem1-read32-le #x00005014)
        (mem1-read32-le #x00005018)
        (mem1-read32-le #x0000501C))
(format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X armirq ~8,'0X ppcirq ~8,'0X~%"
        (mem1-read32-le #x00005024)
        (mem1-read32-le #x0000502C)
        (mem1-read32-le #x00005028)
        (sys.gc::gc-read32 #x00005030)
        (sys.gc::hw-read32 #x038)
        (sys.gc::hw-read32 #x030))
(format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
        *starlet-unmapped*
        sys.gc::*gc-unmapped*
        sys.gc::*io-unknown-count*)
