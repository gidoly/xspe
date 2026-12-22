;;;; wii_lle_live_starlet_thumb_swi_dabt_ipc_batch226.lisp - Wii LLE Batch 226:
;;;; Live Starlet ARM926EJ-S IOS Kernel Primitives (Thumb-1 Interworking BLX/BX,
;;;; SWI #0x26 Syscall Dispatch #xFFFF0008, User/SVC Mode Transition,
;;;; CP15 MMU Data Abort #xFFFF0010 Fault Recovery) + Broadway Hollywood IPC.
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

;;; Shared MEM2 mailbox layout (PA 10004000h, Starlet VA 20004000h, Broadway EA D0004000h):
;;;   +00h: thumb_res       (740B0226h)
;;;   +04h: thumb_lr        (FFFF023Ch)
;;;   +08h: swi_res         (5C000226h)
;;;   +0Ch: swi_num         (00000026h)
;;;   +10h: swi_spsr        (000000D0h)
;;;   +14h: swi_lr          (FFFF024Ch)
;;;   +18h: usr_cpsr        (000000D0h)
;;;   +1Ch: dabt_dfsr       (00000005h)
;;;   +20h: dabt_far        (30000000h)
;;;   +24h: dabt_spsr       (000000D0h)
;;;   +28h: dabt_lr         (FFFF0264h)
;;;   +2Ch: dabt_recovered  (00000001h)
;;;   +30h: svc_cpsr_post   (00000053h)
;;;   +34h: sctlr_saved     (00002079h: M=1, V=1)
;;;   +38h: ack_status      (A5A50226h)
;;;   +3Ch: done            (00000001h)
;;;   +40h: status_irq      (A5A50226h)
;;;   +44h: verify_ok (BE)  (600D0226h)

(gc-reset)
(sys.gc::dol-boot)
(starlet-reset)
(starlet-set-ipc-lle 1)

;; Disable Boot0 ROM overlay so high vectors FFFF0000h map straight to Starlet SRAM.
(sys.gc::hw-write32 #x18C #x1000)

;; Clear shared mailbox words.
(dotimes (i 24)
  (sys.gc::gc-write32 (+ #x10004000 (* i 4)) 0))

;; Build ARMv5TEJ L1 section table in MEM1 at PA 00004000h (little-endian descriptors):
;; Away from Broadway code at PA 00010000h (EA 80010000h).
;; L1[0x300] (VA 30000000h) is intentionally left 0 to trigger a Section Translation Fault.
(mem-write 32 #x00004350 #x0D400C02 :le) ; L1[0x0D4]: VA 0D400000h -> PA 0D400000h (low SRAM)
(mem-write 32 #x00004360 #x0D800C02 :le) ; L1[0x0D8]: VA 0D800000h -> PA 0D800000h (Hollywood MMIO)
(mem-write 32 #x00004800 #x10000C02 :le) ; L1[0x200]: VA 20000000h -> PA 10000000h (MEM2 alias)
(mem-write 32 #x00004C00 #x00000000 :le) ; L1[0x300]: VA 30000000h -> UNMAPPED (DABT test)
(mem-write 32 #x00007FFC #xFFF00C02 :le) ; L1[0xFFF]: VA FFF00000h -> PA FFF00000h (high SRAM vectors)

;; Clear pending Starlet/PI IRQs and hold Broadway in reset until Starlet kernel primitives finish.
(sys.gc::hw-write32 #x038 #xFFFFFFFF)
(sys.gc::hw-write32 #x030 #xFFFFFFFF)
(sys.gc::hw-write32 #x194 #xFFFFFFDF)

;; 1. Starlet SRAM vectors (000h..01Ch), SVC (080h), DABT (0E0h), IRQ (120h),
;;    Thumb-1 subroutine (180h), and main entry (200h).
;; Vectors (000h..01Ch)
(starlet-sram-write32 #x000 #xEA00007E) ; Reset -> main (200h)
(starlet-sram-write32 #x004 #xEAFFFFFE) ; UND -> B .
(starlet-sram-write32 #x008 #xEA00001C) ; SVC -> svc (080h)
(starlet-sram-write32 #x00C #xEAFFFFFE) ; PABT -> B .
(starlet-sram-write32 #x010 #xEA000032) ; DABT -> dabt (0E0h)
(starlet-sram-write32 #x014 #xEAFFFFFE) ; rsvd -> B .
(starlet-sram-write32 #x018 #xEA000040) ; IRQ -> irq (120h)
(starlet-sram-write32 #x01C #xEAFFFFFE) ; FIQ -> B .

;; SVC handler (080h)
(starlet-sram-write32 #x080 #xE51E4004) ; LDR R4, [LR, #-4] (SWI insn)
(starlet-sram-write32 #x084 #xE3C444FF) ; BIC R4, R4, #0xFF000000 (swi_num)
(starlet-sram-write32 #x088 #xE3540026) ; CMP R4, #0x26
(starlet-sram-write32 #x08C #x1A000005) ; BNE svc_priv (0A8h)
(starlet-sram-write32 #x090 #xE14F3000) ; MRS R3, SPSR
(starlet-sram-write32 #x094 #xE589400C) ; STR R4, [R9, #0x0C] ; swi_num
(starlet-sram-write32 #x098 #xE5893010) ; STR R3, [R9, #0x10] ; swi_spsr
(starlet-sram-write32 #x09C #xE589E014) ; STR LR, [R9, #0x14] ; swi_lr
(starlet-sram-write32 #x0A0 #xE59F0010) ; LDR R0, =5C000226h (0B8h)
(starlet-sram-write32 #x0A4 #xE1B0F00E) ; MOVS PC, LR (return to User)
(starlet-sram-write32 #x0A8 #xE3A03053) ; svc_priv: MOV R3, #0x53 (SVC, I=0)
(starlet-sram-write32 #x0AC #xE16FF003) ; MSR SPSR_cxsf, R3
(starlet-sram-write32 #x0B0 #xE1B0F00E) ; MOVS PC, LR (return to SVC)
(starlet-sram-write32 #x0B4 #xE1A00000) ; NOP align
(starlet-sram-write32 #x0B8 #x5C000226) ; LIT swi_res

;; DABT handler (0E0h)
(starlet-sram-write32 #x0E0 #xEE152F10) ; MRC p15, 0, R2, c5, c0, 0 ; DFSR
(starlet-sram-write32 #x0E4 #xE589201C) ; STR R2, [R9, #0x1C] ; dabt_dfsr
(starlet-sram-write32 #x0E8 #xEE162F10) ; MRC p15, 0, R2, c6, c0, 0 ; FAR
(starlet-sram-write32 #x0EC #xE5892020) ; STR R2, [R9, #0x20] ; dabt_far
(starlet-sram-write32 #x0F0 #xE14F2000) ; MRS R2, SPSR
(starlet-sram-write32 #x0F4 #xE5892024) ; STR R2, [R9, #0x24] ; dabt_spsr
(starlet-sram-write32 #x0F8 #xE589E028) ; STR LR, [R9, #0x28] ; dabt_lr
(starlet-sram-write32 #x0FC #xE25EF004) ; SUBS PC, LR, #4 (skip faulting LDR)

;; IRQ handler (120h, straight-line, NEVER clobbers LR_irq)
(starlet-sram-write32 #x120 #xE59FA024) ; LDR R10, =0D800000h (14Ch)
(starlet-sram-write32 #x124 #xE59A8000) ; LDR R8, [R10, #0x00] ; HW_IPC_PPCMSG
(starlet-sram-write32 #x128 #xE59F2020) ; LDR R2, =A5A50226h (150h)
(starlet-sram-write32 #x12C #xE5892038) ; STR R2, [R9, #0x38] ; ack_status
(starlet-sram-write32 #x130 #xE58A8008) ; STR R8, [R10, #0x08] ; HW_IPC_ARMMSG
(starlet-sram-write32 #x134 #xE3A04015) ; MOV R4, #0x15 ; IY1|Y1|X1
(starlet-sram-write32 #x138 #xE58A400C) ; STR R4, [R10, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x13C #xE3A04101) ; MOV R4, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x140 #xE58A4038) ; STR R4, [R10, #0x38] ; W1C HW_ARMIRQFLAG.IPC
(starlet-sram-write32 #x144 #xE25EF004) ; SUBS PC, LR, #4
(starlet-sram-write32 #x148 #xE1A00000) ; NOP align
(starlet-sram-write32 #x14C #x0D800000) ; LIT hw_base
(starlet-sram-write32 #x150 #xA5A50226) ; LIT ack_status

;; Thumb-1 subroutine (180h): computes R0 = 740B0226h and returns via BX LR
(starlet-sram-write32 #x180 #x02002074) ; MOVS R0, #0x74; LSLS R0, R0, #8
(starlet-sram-write32 #x184 #x0200300B) ; ADDS R0, #0x0B; LSLS R0, R0, #8
(starlet-sram-write32 #x188 #x02003002) ; ADDS R0, #0x02; LSLS R0, R0, #8
(starlet-sram-write32 #x18C #x47703026) ; ADDS R0, #0x26; BX LR

;; Main entry (200h)
(starlet-sram-write32 #x200 #xE59F00B8) ; LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x204 #xE3A02A01) ; MOV R2, #0x1000
(starlet-sram-write32 #x208 #xE580218C) ; STR R2, [R0, #0x18C] ; HW_BOOT0
(starlet-sram-write32 #x20C #xE59F20B0) ; LDR R2, =00004000h (2C4h) ; l1_pa
(starlet-sram-write32 #x210 #xEE022F10) ; MCR p15, 0, R2, c2, c0, 0 ; TTBR0
(starlet-sram-write32 #x214 #xE3A02003) ; MOV R2, #3 ; domain 0 manager
(starlet-sram-write32 #x218 #xEE032F10) ; MCR p15, 0, R2, c3, c0, 0 ; DACR
(starlet-sram-write32 #x21C #xEE112F10) ; MRC p15, 0, R2, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x220 #xE3822001) ; ORR R2, R2, #1 ; SCTLR.M = 1
(starlet-sram-write32 #x224 #xEE012F10) ; MCR p15, 0, R2, c1, c0, 0 ; MMU ON
(starlet-sram-write32 #x228 #xE59F9098) ; LDR R9, =20004000h (2C8h) ; mb_va
(starlet-sram-write32 #x22C #xEE116F10) ; MRC p15, 0, R6, c1, c0, 0 ; SCTLR
(starlet-sram-write32 #x230 #xE5896034) ; STR R6, [R9, #0x34] ; sctlr_saved
(starlet-sram-write32 #x234 #xE59F4090) ; LDR R4, =0D400181h (2CCh) ; thumb_sub
(starlet-sram-write32 #x238 #xE12FFF34) ; BLX R4 (LR = FFFF023Ch)
(starlet-sram-write32 #x23C #xE5890000) ; STR R0, [R9, #0x00] ; thumb_res
(starlet-sram-write32 #x240 #xE589E004) ; STR LR, [R9, #0x04] ; thumb_lr
(starlet-sram-write32 #x244 #xE321F0D0) ; MSR CPSR_c, #0xD0 (User mode)
(starlet-sram-write32 #x248 #xEF000026) ; SWI #0x26 (LR_svc = FFFF024Ch)
(starlet-sram-write32 #x24C #xE5890008) ; STR R0, [R9, #0x08] ; swi_res
(starlet-sram-write32 #x250 #xE10F2000) ; MRS R2, CPSR
(starlet-sram-write32 #x254 #xE5892018) ; STR R2, [R9, #0x18] ; usr_cpsr
(starlet-sram-write32 #x258 #xE59F5070) ; LDR R5, =30000000h (2D0h) ; unmapped
(starlet-sram-write32 #x25C #xE5956000) ; LDR R6, [R5] -> DABT (LR=FFFF0264h)
(starlet-sram-write32 #x260 #xE3A02001) ; MOV R2, #1 (resumes after SUBS PC,LR,4)
(starlet-sram-write32 #x264 #xE589202C) ; STR R2, [R9, #0x2C] ; dabt_recovered
(starlet-sram-write32 #x268 #xEF000001) ; SWI #0x01 (priv return -> SVC 53h)
(starlet-sram-write32 #x26C #xE10F2000) ; MRS R2, CPSR
(starlet-sram-write32 #x270 #xE5892030) ; STR R2, [R9, #0x30] ; svc_cpsr_post
(starlet-sram-write32 #x274 #xE59F0044) ; LDR R0, =0D800000h (2C0h)
(starlet-sram-write32 #x278 #xE3A02010) ; MOV R2, #0x10 ; IY1
(starlet-sram-write32 #x27C #xE580200C) ; STR R2, [R0, #0x0C] ; HW_IPC_ARMCTRL
(starlet-sram-write32 #x280 #xE3A02101) ; MOV R2, #0x40000000 (+hw-irq-ipc+)
(starlet-sram-write32 #x284 #xE580203C) ; STR R2, [R0, #0x3C] ; HW_ARMIRQMASK
(starlet-sram-write32 #x288 #xE3E02000) ; MVN R2, #0 (FFFFFFFFh)
(starlet-sram-write32 #x28C #xE5802194) ; STR R2, [R0, #0x194] ; HW_RESETS (release Broadway)
(starlet-sram-write32 #x290 #xE3A02000) ; MOV R2, #0
(starlet-sram-write32 #x294 #xEE070F90) ; MCR p15, 0, R2, c7, c0, 4 ; WFI
(starlet-sram-write32 #x298 #xEAFFFFFD) ; B wfi_loop (294h)
;; Literal pool (2C0h)
(starlet-sram-write32 #x2C0 #x0D800000) ; LIT hw_base
(starlet-sram-write32 #x2C4 #x00004000) ; LIT l1_pa
(starlet-sram-write32 #x2C8 #x20004000) ; LIT mb_va
(starlet-sram-write32 #x2CC #x0D400181) ; LIT thumb_sub (bit 0 = 1)
(starlet-sram-write32 #x2D0 #x30000000) ; LIT unmapped_va

;; 2. Broadway external interrupt handler at physical 00000500h (real mode, MSR[DR]=0):
(write-ppc-words
 #x00000500
 (sys.gc::ppu-assemble
  '((lis 10 #x0D00)
    (lwz 11 #x08 10)                     ; HW_IPC_ARMMSG (10004000h)
    (li 8 #x38)
    (lwbrx 12 11 8)                      ; ack_status (LE->BE) = A5A50226h
    (li 8 #x40) (stwbrx 12 11 8)         ; status_irq = A5A50226h
    (li 9 1)
    (li 8 #x3C) (stwbrx 9 11 8)          ; done = 1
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
         (lis 5 #xD000) (ori 5 5 #x4000)     ; r5 = MB_EA (D0004000h)
         ;; Send IPC ping to Starlet SRAM IRQ handler (FFFF0018h)
         (lis 6 #x1000) (ori 6 6 #x4000)
         (stw 6 0 3)                         ; HW_IPC_PPCMSG = 10004000h
         (li 6 #x11) (stw 6 4 3)             ; HW_IPC_PPCCTRL = IY1|X1
         wait_ack
         (li 8 #x3C) (lwbrx 7 5 8)
         (cmpwi 7 0)
         (beq wait_ack)
         ;; Verify all Starlet ARM926EJ-S IOS kernel primitive results
         (li 8 #x00) (lwbrx 7 5 8)
         (lis 9 #x740B) (ori 9 9 #x0226)
         (cmpw 7 9) (bne fail)               ; thumb_res == 740B0226h
         (li 8 #x04) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x023C)
         (cmpw 7 9) (bne fail)               ; thumb_lr == FFFF023Ch
         (li 8 #x08) (lwbrx 7 5 8)
         (lis 9 #x5C00) (ori 9 9 #x0226)
         (cmpw 7 9) (bne fail)               ; swi_res == 5C000226h
         (li 8 #x0C) (lwbrx 7 5 8)
         (cmpwi 7 #x26) (bne fail)           ; swi_num == 26h
         (li 8 #x10) (lwbrx 7 5 8)
         (cmpwi 7 #xD0) (bne fail)           ; swi_spsr == D0h
         (li 8 #x14) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x024C)
         (cmpw 7 9) (bne fail)               ; swi_lr == FFFF024Ch
         (li 8 #x18) (lwbrx 7 5 8)
         (cmpwi 7 #xD0) (bne fail)           ; usr_cpsr == D0h
         (li 8 #x1C) (lwbrx 7 5 8)
         (cmpwi 7 #x05) (bne fail)           ; dabt_dfsr == 05h
         (li 8 #x20) (lwbrx 7 5 8)
         (lis 9 #x3000) (ori 9 9 #x0000)
         (cmpw 7 9) (bne fail)               ; dabt_far == 30000000h
         (li 8 #x24) (lwbrx 7 5 8)
         (cmpwi 7 #xD0) (bne fail)           ; dabt_spsr == D0h
         (li 8 #x28) (lwbrx 7 5 8)
         (lis 9 #xFFFF) (ori 9 9 #x0264)
         (cmpw 7 9) (bne fail)               ; dabt_lr == FFFF0264h
         (li 8 #x2C) (lwbrx 7 5 8)
         (cmpwi 7 1) (bne fail)              ; dabt_recovered == 1
         (li 8 #x30) (lwbrx 7 5 8)
         (cmpwi 7 #x53) (bne fail)           ; svc_cpsr_post == 53h
         (li 8 #x40) (lwbrx 7 5 8)
         (lis 9 #xA5A5) (ori 9 9 #x0226)
         (cmpw 7 9) (bne fail)               ; status_irq == A5A50226h
         (lis 9 #x600D) (ori 9 9 #x0226)
         (stw 9 #x44 5)
         (b spin)
         fail
         (lis 9 #xDEAD) (ori 9 9 #x0226)
         (stw 9 #x44 5)
         spin
         (b spin))))
  (write-ppc-words #x00010000 (sys.gc::ppu-assemble prog #x80010000)))

;; 4. Start Broadway PC at 80010000h (held in reset until Starlet releases it).
(setq sys.gc::*now* 0)
(setf (sys.gc::ppu-pc sys.gc::*cpu*) #x80010000)
(starlet-step-dual 2048 4)

(let ((sctlr (mem2-read32-le #x10004034)))
  (format t "thumb: res ~8,'0X lr ~8,'0X~%"
          (mem2-read32-le #x10004000)
          (mem2-read32-le #x10004004))
  (format t "swi: num ~8,'0X spsr ~8,'0X lr ~8,'0X res ~8,'0X usr-cpsr ~8,'0X svc-post ~8,'0X~%"
          (mem2-read32-le #x1000400C)
          (mem2-read32-le #x10004010)
          (mem2-read32-le #x10004014)
          (mem2-read32-le #x10004008)
          (mem2-read32-le #x10004018)
          (mem2-read32-le #x10004030))
  (format t "dabt: dfsr ~8,'0X far ~8,'0X spsr ~8,'0X lr ~8,'0X recovered ~D mmu-faults ~D~%"
          (mem2-read32-le #x1000401C)
          (mem2-read32-le #x10004020)
          (mem2-read32-le #x10004024)
          (mem2-read32-le #x10004028)
          (mem2-read32-le #x1000402C)
          *starlet-mmu-faults*)
  (format t "ipc: ack ~8,'0X irq ~8,'0X done ~D verify ~8,'0X~%"
          (mem2-read32-le #x10004038)
          (mem2-read32-le #x10004040)
          (mem2-read32-le #x1000403C)
          (sys.gc::gc-read32 #x10004044))
  (format t "mmu-irqs: sctlr ~8,'0X sctlr-m ~D sctlr-v ~D armirq ~8,'0X ppcirq ~8,'0X~%"
          sctlr
          (logand sctlr 1)
          (logand (ash sctlr -13) 1)
          (sys.gc::hw-read32 #x038)
          (sys.gc::hw-read32 #x030))
  (format t "faults: arm-unmap ~D gc-unmap ~D io-unknown ~D~%"
          *starlet-unmapped*
          sys.gc::*gc-unmapped*
          sys.gc::*io-unknown-count*))
