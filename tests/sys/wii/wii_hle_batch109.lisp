;;;; wii_hle_batch109.lisp - Wii HLE/MLE/LLE Batch 109: Live Broadway PPC32 exception vectors
;;;; (0x500 External Interrupt via PE_FINISH/PI, 0x900 Decrementer, 0xC00 SC syscall) and
;;;; IBAT/DBAT MEM1 + MEM2 + Hollywood/GC MMIO mapping verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)
(dol-boot)

;; Clear MEM1 (00004000h) and MEM2 (10004000h) mailbox regions.
(dotimes (i 16)
  (gc-write32 (+ #x00004000 (ash i 2)) 0)
  (gc-write32 (+ #x10004000 (ash i 2)) 0))

;; Clear initial PI_INTSR causes (keep +rsw-up+ = 00010000h) and mask all IRQs.
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0C003004 0)

;; === Exception vector 0x500: External Interrupt (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000500 #x3D400C00) ; lis r10, 0x0C00 (GC MMIO PA)
(gc-write32 #x00000504 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR before ack)
(gc-write32 #x00000508 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x0000050C #x916C000C) ; stw r11, 0x0C(r12) (save PI_INTSR before)
(gc-write32 #x00000510 #x3920000A) ; li r9, 0x000A (PE FIN_EN | FIN_STATUS W1C)
(gc-write32 #x00000514 #xB12A100A) ; sth r9, 0x100A(r10) (W1C PE_SR FINISH)
(gc-write32 #x00000518 #x816A3000) ; lwz r11, 0x3000(r10) (PI_INTSR after ack)
(gc-write32 #x0000051C #x916C0010) ; stw r11, 0x10(r12) (save PI_INTSR after)
(gc-write32 #x00000520 #x812C0008) ; lwz r9, 0x08(r12) (IRQ count)
(gc-write32 #x00000524 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000528 #x912C0008) ; stw r9, 0x08(r12)
(gc-write32 #x0000052C #x4C000064) ; rfi

;; === Exception vector 0x900: Decrementer (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000900 #x3D207FFF) ; lis r9, 0x7FFF
(gc-write32 #x00000904 #x6129FFFF) ; ori r9, r9, 0xFFFF
(gc-write32 #x00000908 #x7D3603A6) ; mtdec r9 (reset DEC to 0x7FFFFFFF)
(gc-write32 #x0000090C #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x00000910 #x812C0014) ; lwz r9, 0x14(r12) (DEC count)
(gc-write32 #x00000914 #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000918 #x912C0014) ; stw r9, 0x14(r12)
(gc-write32 #x0000091C #x4C000064) ; rfi

;; === Exception vector 0xC00: System Call (real mode, MSR.IR=0 DR=0 EE=0) ===
(gc-write32 #x00000C00 #x6C635A5A) ; xoris r3, r3, 0x5A5A (r3 ^= 0x5A5A0000)
(gc-write32 #x00000C04 #x39804000) ; li r12, 0x4000 (MEM1 mailbox PA)
(gc-write32 #x00000C08 #x812C0000) ; lwz r9, 0x00(r12) (SC count)
(gc-write32 #x00000C0C #x39290001) ; addi r9, r9, 1
(gc-write32 #x00000C10 #x912C0000) ; stw r9, 0x00(r12)
(gc-write32 #x00000C14 #x4C000064) ; rfi

;; === Main Broadway PPC32 routine at VA 0x80003100 (PA 0x00003100, MSR.IR|DR|EE) ===
(gc-write32 #x00003100 #x3DC08000) ; lis r14, 0x8000
(gc-write32 #x00003104 #x61CE4000) ; ori r14, 0x4000 (MEM1 mailbox VA)
(gc-write32 #x00003108 #x3DE09000) ; lis r15, 0x9000
(gc-write32 #x0000310C #x61EF4000) ; ori r15, 0x4000 (MEM2 mailbox VA)
(gc-write32 #x00003110 #x3E00CC00) ; lis r16, 0xCC00 (GC MMIO VA via DBAT1)
(gc-write32 #x00003114 #x38601234) ; li r3, 0x1234
(gc-write32 #x00003118 #x44000002) ; sc (-> 0xC00 vector)
(gc-write32 #x0000311C #x906E0004) ; stw r3, 0x04(r14) (save sc result)
(gc-write32 #x00003120 #x39200002) ; li r9, 0x0002 (PE FINISH_INT_EN)
(gc-write32 #x00003124 #xB130100A) ; sth r9, 0x100A(r16) (PE_SR = 0x0002)
(gc-write32 #x00003128 #x39200400) ; li r9, 0x0400 (+int-pe-finish+)
(gc-write32 #x0000312C #x91303004) ; stw r9, 0x3004(r16) (PI_INTMR = 0x0400)
(gc-write32 #x00003130 #x62118000) ; ori r17, r16, 0x8000 (WGP VA 0xCC008000)
(gc-write32 #x00003134 #x39200061) ; li r9, 0x61 (GX BP opcode)
(gc-write32 #x00003138 #x99310000) ; stb r9, 0(r17)
(gc-write32 #x0000313C #x3D204500) ; lis r9, 0x4500
(gc-write32 #x00003140 #x61290002) ; ori r9, r9, 0x0002 (BP 0x45 DrawDone)
(gc-write32 #x00003144 #x91310000) ; stw r9, 0(r17) (trigger PE_FINISH)
(gc-write32 #x00003148 #x812E0008) ; poll_irq: lwz r9, 0x08(r14)
(gc-write32 #x0000314C #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003150 #x4182FFF8) ; beq poll_irq
(gc-write32 #x00003154 #x39200001) ; li r9, 1
(gc-write32 #x00003158 #x7D3603A6) ; mtdec r9 (short DEC)
(gc-write32 #x0000315C #x812E0014) ; poll_dec: lwz r9, 0x14(r14)
(gc-write32 #x00003160 #x2C090000) ; cmpwi r9, 0
(gc-write32 #x00003164 #x4182FFF8) ; beq poll_dec
(gc-write32 #x00003168 #x812E0000) ; lwz r9, 0x00(r14) (sc count)
(gc-write32 #x0000316C #x912F0000) ; stw r9, 0x00(r15)
(gc-write32 #x00003170 #x812E0004) ; lwz r9, 0x04(r14) (sc result)
(gc-write32 #x00003174 #x912F0004) ; stw r9, 0x04(r15)
(gc-write32 #x00003178 #x812E0008) ; lwz r9, 0x08(r14) (irq count)
(gc-write32 #x0000317C #x912F0008) ; stw r9, 0x08(r15)
(gc-write32 #x00003180 #x812E0014) ; lwz r9, 0x14(r14) (dec count)
(gc-write32 #x00003184 #x912F000C) ; stw r9, 0x0C(r15)
(gc-write32 #x00003188 #x3D20B109) ; lis r9, 0xB109
(gc-write32 #x0000318C #x6129D00E) ; ori r9, r9, 0xD00E (done marker)
(gc-write32 #x00003190 #x912E0018) ; stw r9, 0x18(r14) (MEM1 done)
(gc-write32 #x00003194 #x912F0010) ; stw r9, 0x10(r15) (MEM2 done)
(gc-write32 #x00003198 #x48000000) ; b .

;; Execute Broadway PPC32 with MSR.EE|IR|DR until MEM1 done marker appears.
(let ((cpu *cpu*))
  (setf (ppu-pc cpu) #x80003100
        (ppu-npc cpu) #x80003100
        (ppu-msr cpu) #x00008030
        (aref (ppu-gpr cpu) 3) 0)
  (dotimes (i 200)
    (when (/= (gc-read32 #x10004010) #xB109D00E)
      (if (= (take-interrupt cpu) 0)
          (gc-step-one cpu 1)
          (setq *now* (+ *now* 1)))
      (when (>= *now* *next-event*)
        (run-events))))
  (let ((ibat0u (aref (ppu-spr cpu) 528))
        (ibat0l (aref (ppu-spr cpu) 529))
        (dbat0u (aref (ppu-spr cpu) 536))
        (dbat0l (aref (ppu-spr cpu) 537))
        (dbat1u (aref (ppu-spr cpu) 538))
        (dbat1l (aref (ppu-spr cpu) 539))
        (dbat4u (aref (ppu-spr cpu) 568))
        (dbat4l (aref (ppu-spr cpu) 569))
        (dbat5u (aref (ppu-spr cpu) 570))
        (dbat5l (aref (ppu-spr cpu) 571))
        (sc-cnt (gc-read32 #x00004000))
        (sc-res (gc-read32 #x00004004))
        (r3-val (aref (ppu-gpr cpu) 3))
        (irq-cnt (gc-read32 #x00004008))
        (pi-pre  (gc-read32 #x0000400C))
        (pi-post (gc-read32 #x00004010))
        (dec-cnt (gc-read32 #x00004014))
        (m1-done (gc-read32 #x00004018))
        (m2-sc   (gc-read32 #x10004000))
        (m2-res  (gc-read32 #x10004004))
        (m2-irq  (gc-read32 #x10004008))
        (m2-dec  (gc-read32 #x1000400C))
        (m2-done (gc-read32 #x10004010))
        (pe-end  (gc-read16 #x0C00100A))
        (pi-end  (gc-read32 #x0C003000))
        (pend    (if (pi-pending-p) 1 0))
        (dec-hi  (if (>= (aref (ppu-spr cpu) 22) #x7FFFFF00) 1 0)))
    (declare (type u32 ibat0u ibat0l dbat0u dbat0l dbat1u dbat1l dbat4u dbat4l dbat5u dbat5l
                   sc-cnt sc-res r3-val irq-cnt pi-pre pi-post dec-cnt m1-done
                   m2-sc m2-res m2-irq m2-dec m2-done pi-end pend dec-hi)
             (type u16 pe-end))
    (format t "bats: i0 ~8,'0X/~8,'0X d0 ~8,'0X/~8,'0X d1 ~8,'0X/~8,'0X d4 ~8,'0X/~8,'0X d5 ~8,'0X/~8,'0X~%"
            ibat0u ibat0l dbat0u dbat0l dbat1u dbat1l dbat4u dbat4l dbat5u dbat5l)
    (format t "sc-vec: cnt ~D res ~8,'0X r3 ~8,'0X~%" sc-cnt sc-res r3-val)
    (format t "ext-irq: cnt ~D pre ~8,'0X post ~8,'0X pe ~4,'0X pi ~8,'0X pend ~D~%"
            irq-cnt pi-pre pi-post pe-end pi-end pend)
    (format t "dec-irq: cnt ~D reset-hi ~D~%" dec-cnt dec-hi)
    (format t "mem-sync: m1 ~8,'0X m2 ~D/~8,'0X/~D/~D/~8,'0X~%"
            m1-done m2-sc m2-res m2-irq m2-dec m2-done)))

(format t "unmapped: ~D io-unknown: ~D~%" *gc-unmapped* *io-unknown-count*)
(format t "hle-batch109: done~%")
