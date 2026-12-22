;;;; starlet_lle_batch94.lisp - Wii LLE Batch 94: Live Starlet ARM+Thumb mixed 2-thread
;;;; preemptive context switch via Hollywood HW_TIMER IRQ + Thumb SWI IPC reply to Broadway.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live Hollywood hardware.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)
(sys.gc::dol-boot-more)
(starlet-set-ipc-lle 1)

;; Release Broadway and configure IBAT0/DBAT0 (80000000h -> MEM1 00000000h).
(sys.gc::hw-write32-raw #x194 #xFFFFFFFF)
(sys.gc::hw-write32-raw #x004 #x00000010) ; HW_IPC_PPCCTRL.IY1 = 1
(sys.gc::hw-write32-raw #x034 sys.gc::+hw-irq-ipc+) ; HW_PPCIRQMASK = IPC
(let ((cpu sys.gc::*cpu*))
  (setf (aref (sys.gc::ppu-spr cpu) 528) #x80001FFF  ; IBAT0U
        (aref (sys.gc::ppu-spr cpu) 529) #x00000002  ; IBAT0L
        (aref (sys.gc::ppu-spr cpu) 536) #x80001FFF  ; DBAT0U
        (aref (sys.gc::ppu-spr cpu) 537) #x00000002  ; DBAT0L
        (sys.gc::ppu-msr cpu) #x00000030             ; IR | DR
        (sys.gc::ppu-pc cpu)  #x80003100
        (aref (sys.gc::ppu-gpr cpu) 3) 0))

;; Minimal Broadway PPC32 stub at 80003100h (PA 00003100h):
;;   lis r4, 0x9000       ; 3C809000
;;   ori r4, r4, 0x3010   ; 60843010 (MEM2 CTX_BASE+0x10 IPC reply -> PA 10003010h)
;;   lwz r3, 0(r4)        ; 80640000 (BE read of LE B0000001h -> 010000B0h)
;;   b .                  ; 48000000
(sys.gc::gc-write32 #x00003100 #x3C809000)
(sys.gc::gc-write32 #x00003104 #x60843010)
(sys.gc::gc-write32 #x00003108 #x80640000)
(sys.gc::gc-write32 #x0000310C #x48000000)

;; Starlet high vector table:
;;   Boot0 ROM reset vector at FFFF0000h -> INIT (10000000h)
;;   SRAM SVC vector at FFFF0008h -> SVC_HANDLER (10000200h)
;;   SRAM IRQ vector at FFFF0018h -> IRQ_HANDLER (10000100h)
(starlet-boot0-write32 #x00 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x20
(starlet-boot0-write32 #x20 #x10000000) ; INIT
(starlet-sram-write32  #x08 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x28
(starlet-sram-write32  #x28 #x10000200) ; SVC_HANDLER
(starlet-sram-write32  #x18 #xE59FF018) ; LDR PC, [PC, #0x18] -> +0x38
(starlet-sram-write32  #x38 #x10000100) ; IRQ_HANDLER

;; Clear CTX_BASE (10003000h..100030FFh) and TCB0/TCB1 (10003100h..100032FFh).
(dotimes (i #xC0)
  (mem-write 32 (+ #x10003000 (ash i 2)) 0 :le))

;; Seed TCB0 (Thread A: ARM USR mode, CPSR=00000010h, PC=10001000h).
(mem-write 32 #x10003100 #xA0000000 :le) ; R0 (loop counter)
(mem-write 32 #x10003104 #xA0000001 :le) ; R1
(mem-write 32 #x10003108 #x10003020 :le) ; R2 (progress word addr)
(mem-write 32 #x1000310C #xA0000003 :le) ; R3
(mem-write 32 #x10003110 #xA0000004 :le) ; R4
(mem-write 32 #x10003114 #xA0000005 :le) ; R5
(mem-write 32 #x10003118 #xA0000006 :le) ; R6
(mem-write 32 #x1000311C #xA0000007 :le) ; R7
(mem-write 32 #x10003120 #xA0000008 :le) ; R8
(mem-write 32 #x10003124 #xA0000009 :le) ; R9
(mem-write 32 #x10003128 #xA000000A :le) ; R10
(mem-write 32 #x1000312C #xA000000B :le) ; R11
(mem-write 32 #x10003130 #xA000000C :le) ; R12
(mem-write 32 #x10003134 #x10005000 :le) ; SP_usr
(mem-write 32 #x10003138 #xAAAA1111 :le) ; LR_usr
(mem-write 32 #x1000313C #x10001000 :le) ; PC (ARM)
(mem-write 32 #x10003140 #x00000010 :le) ; SPSR (ARM USR, IRQ enabled)

;; Seed TCB1 (Thread B: Thumb USR mode, CPSR=00000030h, PC=10002000h).
(mem-write 32 #x10003200 #xB0000000 :le) ; R0 (syscall arg / loop counter)
(mem-write 32 #x10003204 #xB0000001 :le) ; R1
(mem-write 32 #x10003208 #x10003024 :le) ; R2 (progress word addr)
(mem-write 32 #x1000320C #xB0000003 :le) ; R3
(mem-write 32 #x10003210 #xB0000004 :le) ; R4
(mem-write 32 #x10003214 #xB0000005 :le) ; R5
(mem-write 32 #x10003218 #xB0000006 :le) ; R6
(mem-write 32 #x1000321C #xB0000007 :le) ; R7
(mem-write 32 #x10003220 #xB0000008 :le) ; R8
(mem-write 32 #x10003224 #xB0000009 :le) ; R9
(mem-write 32 #x10003228 #xB000000A :le) ; R10
(mem-write 32 #x1000322C #xB000000B :le) ; R11
(mem-write 32 #x10003230 #xB000000C :le) ; R12
(mem-write 32 #x10003234 #x10005100 :le) ; SP_usr
(mem-write 32 #x10003238 #xBBBB2222 :le) ; LR_usr
(mem-write 32 #x1000323C #x10002000 :le) ; PC (Thumb)
(mem-write 32 #x10003240 #x00000030 :le) ; SPSR (Thumb USR, IRQ enabled)

;; === INIT (10000000h) ===
(mem-write 32 #x10000000 #xE59F0050 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000004 #xE59F1054 :le) ; LDR R1, =0x00001000
(mem-write 32 #x10000008 #xE580118C :le) ; STR R1, [R0, #0x18C] (HW_BOOT0 disable -> SRAM vectors)
(mem-write 32 #x1000000C #xE321F0D2 :le) ; MSR CPSR_c, #0xD2 (IRQ, I=1, F=1)
(mem-write 32 #x10000010 #xE59FD038 :le) ; LDR SP, =SP_IRQ
(mem-write 32 #x10000014 #xE321F0D3 :le) ; MSR CPSR_c, #0xD3 (SVC, I=1, F=1)
(mem-write 32 #x10000018 #xE59FD034 :le) ; LDR SP, =SP_SVC
(mem-write 32 #x1000001C #xE3A01001 :le) ; MOV R1, #1 (HW_IRQ_TIMER)
(mem-write 32 #x10000020 #xE580103C :le) ; STR R1, [R0, #0x3C] (HW_ARMIRQMASK)
(mem-write 32 #x10000024 #xE59FB030 :le) ; LDR R11, =TCB0
(mem-write 32 #x10000028 #xE59B0040 :le) ; LDR R0, [R11, #0x40] (TCB0.SPSR)
(mem-write 32 #x1000002C #xE16FF000 :le) ; MSR SPSR_fsxc, R0
(mem-write 32 #x10000030 #xE59BE03C :le) ; LDR LR, [R11, #0x3C] (TCB0.PC)
(mem-write 32 #x10000034 #xE8DB7FFF :le) ; LDMIA R11, {R0-R14}^
(mem-write 32 #x10000038 #xE1B0F00E :le) ; MOVS PC, LR (enter Thread A ARM USR)
(mem-write 32 #x10000050 #x10004000 :le) ; SP_IRQ
(mem-write 32 #x10000054 #x10004100 :le) ; SP_SVC
(mem-write 32 #x10000058 #x0D800000 :le) ; HW_BASE
(mem-write 32 #x1000005C #x10003100 :le) ; TCB0
(mem-write 32 #x10000060 #x00001000 :le) ; HW_BOOT0_DISABLE

;; === IRQ PREEMPTIVE SCHEDULER (10000100h) ===
(mem-write 32 #x10000100 #xE24EE004 :le) ; SUB LR, LR, #4 (exact PC for ARM & Thumb)
(mem-write 32 #x10000104 #xE58DC000 :le) ; STR R12, [SP, #0]
(mem-write 32 #x10000108 #xE58DB004 :le) ; STR R11, [SP, #4]
(mem-write 32 #x1000010C #xE59FC07C :le) ; LDR R12, =CTX_BASE
(mem-write 32 #x10000110 #xE59CB000 :le) ; LDR R11, [R12, #0] (cur_tid)
(mem-write 32 #x10000114 #xE08CB40B :le) ; ADD R11, R12, R11, LSL #8
(mem-write 32 #x10000118 #xE28BBC01 :le) ; ADD R11, R11, #0x100 (cur TCB)
(mem-write 32 #x1000011C #xE8CB7FFF :le) ; STMIA R11, {R0-R14}^
(mem-write 32 #x10000120 #xE59D0004 :le) ; LDR R0, [SP, #4] (saved R11)
(mem-write 32 #x10000124 #xE58B002C :le) ; STR R0, [R11, #0x2C] (TCB.R11)
(mem-write 32 #x10000128 #xE59D0000 :le) ; LDR R0, [SP, #0] (saved R12)
(mem-write 32 #x1000012C #xE58B0030 :le) ; STR R0, [R11, #0x30] (TCB.R12)
(mem-write 32 #x10000130 #xE58BE03C :le) ; STR LR, [R11, #0x3C] (TCB.PC)
(mem-write 32 #x10000134 #xE14F0000 :le) ; MRS R0, SPSR
(mem-write 32 #x10000138 #xE58B0040 :le) ; STR R0, [R11, #0x40] (TCB.SPSR)
(mem-write 32 #x1000013C #xE59F0050 :le) ; LDR R0, =HW_BASE
(mem-write 32 #x10000140 #xE3A01001 :le) ; MOV R1, #1
(mem-write 32 #x10000144 #xE5801038 :le) ; STR R1, [R0, #0x38] (W1C HW_ARMIRQFLAG.TIMER)
(mem-write 32 #x10000148 #xE3A01000 :le) ; MOV R1, #0
(mem-write 32 #x1000014C #xE5801014 :le) ; STR R1, [R0, #0x14] (disarm HW_ALARM)
(mem-write 32 #x10000150 #xE59C0004 :le) ; LDR R0, [R12, #4] (switch_count)
(mem-write 32 #x10000154 #xE2800001 :le) ; ADD R0, R0, #1
(mem-write 32 #x10000158 #xE58C0004 :le) ; STR R0, [R12, #4]
(mem-write 32 #x1000015C #xE59C1000 :le) ; LDR R1, [R12, #0] (cur_tid)
(mem-write 32 #x10000160 #xE2211001 :le) ; EOR R1, R1, #1 (next_tid)
(mem-write 32 #x10000164 #xE58C1000 :le) ; STR R1, [R12, #0]
(mem-write 32 #x10000168 #xE08CB401 :le) ; ADD R11, R12, R1, LSL #8
(mem-write 32 #x1000016C #xE28BBC01 :le) ; ADD R11, R11, #0x100 (next TCB)
(mem-write 32 #x10000170 #xE59B0040 :le) ; LDR R0, [R11, #0x40] (next TCB.SPSR)
(mem-write 32 #x10000174 #xE16FF000 :le) ; MSR SPSR_fsxc, R0
(mem-write 32 #x10000178 #xE59BE03C :le) ; LDR LR, [R11, #0x3C] (next TCB.PC)
(mem-write 32 #x1000017C #xE8DB7FFF :le) ; LDMIA R11, {R0-R14}^
(mem-write 32 #x10000180 #xE1B0F00E :le) ; MOVS PC, LR (switch to next thread)
(mem-write 32 #x10000190 #x10003000 :le) ; CTX_BASE
(mem-write 32 #x10000194 #x0D800000 :le) ; HW_BASE

;; === SVC HANDLER (10000200h) ===
(mem-write 32 #x10000200 #xE58D1000 :le) ; STR R1, [SP, #0]
(mem-write 32 #x10000204 #xE58D2004 :le) ; STR R2, [SP, #4]
(mem-write 32 #x10000208 #xE58D3008 :le) ; STR R3, [SP, #8]
(mem-write 32 #x1000020C #xE59F104C :le) ; LDR R1, =CTX_BASE
(mem-write 32 #x10000210 #xE581E030 :le) ; STR LR, [R1, #0x30] (saved svc LR)
(mem-write 32 #x10000214 #xE14F2000 :le) ; MRS R2, SPSR
(mem-write 32 #x10000218 #xE5812034 :le) ; STR R2, [R1, #0x34] (saved svc SPSR)
(mem-write 32 #x1000021C #xE55E3002 :le) ; LDRB R3, [LR, #-2] (Thumb SWI imm)
(mem-write 32 #x10000220 #xE5813038 :le) ; STR R3, [R1, #0x38] (saved SWI imm)
(mem-write 32 #x10000224 #xE5912008 :le) ; LDR R2, [R1, #8] (svc_count)
(mem-write 32 #x10000228 #xE2822001 :le) ; ADD R2, R2, #1
(mem-write 32 #x1000022C #xE5812008 :le) ; STR R2, [R1, #8]
(mem-write 32 #x10000230 #xE5810010 :le) ; STR R0, [R1, #0x10] (MEM2 IPC reply for Broadway)
(mem-write 32 #x10000234 #xE59F2028 :le) ; LDR R2, =HW_BASE
(mem-write 32 #x10000238 #xE5820008 :le) ; STR R0, [R2, #0x08] (HW_IPC_ARMMSG)
(mem-write 32 #x1000023C #xE3A03014 :le) ; MOV R3, #0x14 (Y1|IY1)
(mem-write 32 #x10000240 #xE582300C :le) ; STR R3, [R2, #0x0C] (HW_IPC_ARMCTRL)
(mem-write 32 #x10000244 #xE59D1000 :le) ; LDR R1, [SP, #0]
(mem-write 32 #x10000248 #xE59D2004 :le) ; LDR R2, [SP, #4]
(mem-write 32 #x1000024C #xE59D3008 :le) ; LDR R3, [SP, #8]
(mem-write 32 #x10000250 #xE1B0F00E :le) ; MOVS PC, LR (return to Thumb USR)
(mem-write 32 #x10000260 #x10003000 :le) ; CTX_BASE
(mem-write 32 #x10000264 #x0D800000 :le) ; HW_BASE

;; === THREAD A (ARM USR at 10001000h) ===
(mem-write 32 #x10001000 #xE2800001 :le) ; ADD R0, R0, #1
(mem-write 32 #x10001004 #xE5820000 :le) ; STR R0, [R2, #0] (R2 = 10003020h)
(mem-write 32 #x10001008 #xEAFFFFFC :le) ; B 10001000h

;; === THREAD B (Thumb USR at 10002000h) ===
(mem-write 16 #x10002000 #x3001 :le) ; ADD R0, #1 (R0=B0000001h)
(mem-write 16 #x10002002 #xDF2A :le) ; SWI #0x2A (Thumb syscall -> IPC reply)
(mem-write 16 #x10002004 #x3001 :le) ; ADD R0, #1 (R0=B0000002h, post-SWI Thumb)
(mem-write 16 #x10002006 #x6010 :le) ; STR R0, [R2, #0] (R2 = 10003024h)
(mem-write 16 #x10002008 #x3001 :le) ; ADD R0, #1
(mem-write 16 #x1000200A #xE7FC :le) ; B 10002006h

;; Phase 1: Boot Starlet into Thread A (ARM USR) and run a few iterations.
(starlet-step 30)
(let ((tid-p1 (mem-read 32 #x10003000 :le))
      (cpsr-p1 (arm-cpsr *starlet*))
      (a1 (mem-read 32 #x10003020 :le)))
  (declare (type u32 tid-p1 cpsr-p1 a1))

  ;; Phase 2: Fire Hollywood HW_TIMER IRQ -> preempt Thread A (ARM) -> switch to Thread B (Thumb).
  ;; Thread B runs SWI #0x2A, SVC writes IPC reply to Broadway, returns to Thumb, and loops.
  (sys.gc::hw-write32-raw #x010 10)
  (sys.gc::hw-write32-raw #x014 10)
  (starlet-step 80)
  (let ((tid-p2 (mem-read 32 #x10003000 :le))
        (cpsr-p2 (arm-cpsr *starlet*))
        (b1 (mem-read 32 #x10003024 :le)))
    (declare (type u32 tid-p2 cpsr-p2 b1))

    ;; Phase 3: Coupled dual-CPU step lets Broadway read MEM2 IPC reply written by Thumb SWI.
    (starlet-step-dual 6 2)

    ;; Phase 4: Fire Hollywood HW_TIMER IRQ again -> preempt Thread B (Thumb) -> resume Thread A (ARM).
    (sys.gc::hw-write32-raw #x010 20)
    (sys.gc::hw-write32-raw #x014 20)
    (starlet-step 60)
    (let ((tid-p4 (mem-read 32 #x10003000 :le))
          (cpsr-p4 (arm-cpsr *starlet*))
          (a2 (mem-read 32 #x10003020 :le)))
      (declare (type u32 tid-p4 cpsr-p4 a2))

      (format t "sched: p1-tid=~D p1-cpsr=~8,'0X p2-tid=~D p2-cpsr=~8,'0X p4-tid=~D p4-cpsr=~8,'0X switches=~D~%"
              tid-p1 cpsr-p1 tid-p2 cpsr-p2 tid-p4 cpsr-p4
              (mem-read 32 #x10003004 :le))
      (format t "tcb-a: r1=~8,'0X r11=~8,'0X r12=~8,'0X sp=~8,'0X lr=~8,'0X spsr=~8,'0X resumed=~D~%"
              (mem-read 32 #x10003104 :le)
              (mem-read 32 #x1000312C :le)
              (mem-read 32 #x10003130 :le)
              (mem-read 32 #x10003134 :le)
              (mem-read 32 #x10003138 :le)
              (mem-read 32 #x10003140 :le)
              (if (> a2 a1) 1 0))
      (format t "tcb-b: r1=~8,'0X r11=~8,'0X r12=~8,'0X sp=~8,'0X lr=~8,'0X spsr=~8,'0X ran=~D~%"
              (mem-read 32 #x10003204 :le)
              (mem-read 32 #x1000322C :le)
              (mem-read 32 #x10003230 :le)
              (mem-read 32 #x10003234 :le)
              (mem-read 32 #x10003238 :le)
              (mem-read 32 #x10003240 :le)
              (if (>= b1 #xB0000002) 1 0))
      (format t "thumb-svc: count=~D lr=~8,'0X spsr=~8,'0X imm=~2,'0X~%"
              (mem-read 32 #x10003008 :le)
              (mem-read 32 #x10003030 :le)
              (mem-read 32 #x10003034 :le)
              (mem-read 32 #x10003038 :le))
      (format t "ipc-broadway: reply=~8,'0X armmsg=~8,'0X ppcctrl=~8,'0X ppc-r3=~8,'0X~%"
              (mem-read 32 #x10003010 :le)
              (sys.gc::hw-read32-raw #x008)
              (sys.gc::hw-read32-raw #x004)
              (aref (sys.gc::ppu-gpr sys.gc::*cpu*) 3))
      (format t "bus-health: arm-unmap=~D gc-unmap=~D unk=~D~%"
              *starlet-unmapped*
              sys.gc::*gc-unmapped*
              sys.gc::*io-unknown-count*))))
