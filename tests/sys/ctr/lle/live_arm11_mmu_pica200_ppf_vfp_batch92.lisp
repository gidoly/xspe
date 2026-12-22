;;;; live_arm11_mmu_pica200_ppf_vfp_batch92.lisp - 3DS (CTR) LLE Batch 92:
;;;;   Live ARM11 Core 0 CP15 VMSA MMU (L1 Section + L2 Small Page Translation + ASID/CONTEXTIDR +
;;;;   DACR + Section Translation & Domain Data Abort Fault Recovery) + Live PICA200 GPU Command List
;;;;   (P3D IRQ SPI #x2F) + Live PSC1 MemoryFill (SPI #x2D) + PPF DisplayTransfer RGBA8->RGB565
;;;;   into VRAM (SPI #x2E) + Live VFPv2 FP32/FP64 (FMACS / FSQRTS / FDIVD) Integration Test:
;;;;   - Live ARM11 Core 0 executes in lle-step:
;;;;     1) Enables VFPv2 (CPACR CP10/CP11 full access + FPEXC.EN=1) and CP15 VMSA MMU with
;;;;        TTBR0=#x20000000, DACR=#x00000007 (Dom0=Manager, Dom1=Client, Dom2=NoAccess),
;;;;        CONTEXTIDR=#x0000925A (ASID=#x5A), and HIVECS (#xFFFF0000 -> PA #x1FFF4000).
;;;;     2) Unmasks IRQs (CPSR_c=#x53) with live High Vector DABT (#xFFFF0010) and IRQ (#xFFFF0018)
;;;;        handlers.
;;;;     3) Verifies L1 Section VA alias (#xC0000100 -> PA #x20100100) and L2 Small Page VA alias
;;;;        (#xD0000040 -> PA #x20110040) writes reading back at target physical addresses.
;;;;     4) Triggers Data Abort #1 (Unmapped L1 Section Translation Fault on VA #xE1000000):
;;;;        DABT handler verifies DFSR=#x00000005 and FAR=#xE1000000, maps L1 section -> PA #x20200000,
;;;;        issues TLBIALL, and resumes via SUBS pc, lr, #8; load reads sentinel #x92DAB701.
;;;;     5) Triggers Data Abort #2 (L1 Section Domain Fault on Domain-2 write to VA #xE2000000):
;;;;        DABT handler verifies DFSR=#x00000829 and FAR=#xE2000000, upgrades DACR -> #x00000017
;;;;        (Dom2=Client), issues TLBIALL, and resumes; store writes #x92D0AA22 to PA #x20300000.
;;;;     6) Submits a live PICA200 GPU Command List (viewport, scissor, color/depth FB, jump to
;;;;        list B, P3D IRQ request #x92) via #x104018E0..#x104018F0; live IRQ handler catches
;;;;        GIC SPI #x2F, clears #x10401044, writes GICC_EOIR, and ARM11 verifies PICA200 state regs.
;;;;     7) Runs live PSC1 MemoryFill (#x10400020..#x1040002C) filling 8x8 RGBA8 pixels (#xA86C58FF)
;;;;        at FCRAM #x20010000..#x200100FF; live IRQ handler catches GIC SPI #x2D and clears #x1040002C.
;;;;     8) Runs live PPF DisplayTransfer (#x10400C00..#x10400C18) converting 8x8 linear RGBA8 ->
;;;;        linear RGB565 (#xAB6B) into VRAM #x18040000..#x1804007F; live IRQ handler catches
;;;;        GIC SPI #x2E and clears #x10400C18; ARM11 reads back VRAM pixels (#xAB6BAB6B) on-CPU.
;;;;     9) Executes live VFPv2 FP32/FP64 arithmetic:
;;;;        * FMACS (VMLA.F32): 3.25f + 1.5f * 2.5f = 7.0f (#x40E00000)
;;;;        * FSQRTS (VSQRT.F32): sqrt(20.25f) = 4.5f (#x40900000)
;;;;        * FDIVD (VDIV.F64): 1.0 / 3.0 = #x3FD55555_55555555
;;;;   - Verifies clean final state: ARM11 Core 0 parked, *lle-fault* == 0, *gpu-irq-latch* == 0,
;;;;     arm-irq-line == 0 on ARM11 Core 0 & ARM9, GICC_IAR == 1023, and *lle-unmapped* == u0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail* *emit-pc* *emit-lit*)
         (type u8 *emit-arm9*))
(defparameter *fail* 0)
(defparameter *emit-pc* 0)
(defparameter *emit-lit* 0)
(defparameter *emit-arm9* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-spi (id)
  (declare (type u32 id))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8)))
    (declare (type u32 word bit tw tb))
    (setq *bus-master* 0)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (let ((taddr (+ #x17E01800 tw)))
      (declare (type u32 taddr))
      (lle-write32 0 taddr (logior (lle-read32 0 taddr) (ash 1 tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1))
  nil)

(defun pica-hdr (id mask extra group)
  (declare (type u32 id mask extra group))
  (logior (logand id #xFFFF)
          (ash (logand mask #xF) 16)
          (ash (logand extra #xFF) 20)
          (ash (logand group 1) 31)))

(defun pica-emit (base idx val hdr)
  (declare (type u32 base idx val hdr))
  (lle-phys-write32 0 (+ base (* idx 8)) val)
  (lle-phys-write32 0 (+ base (* idx 8) 4) hdr)
  (+ idx 1))

(defun emit-w (word)
  (declare (type u32 word))
  (lle-phys-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-phys-write32 *emit-arm9* *emit-lit* val)
    (setq *emit-lit* (+ *emit-lit* 4))
    (emit-w (logior #xE59F0000 (ash (logand rd #xF) 12) (logand off #xFFF))))
  nil)

(defun emit-mov (rd imm8)
  (declare (type u32 rd imm8))
  (emit-w (logior #xE3A00000 (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-and-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2000000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-cmp-imm (rn imm8)
  (declare (type u32 rn imm8))
  (emit-w (logior #xE3500000 (ash (logand rn #xF) 16) (logand imm8 #xFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-b-cond (cond-bits target)
  (declare (type u32 cond-bits target))
  (let* ((t64 target)
         (p64 (+ *emit-pc* 8))
         (delta (- t64 p64))
         (imm24 (logand (ash delta -2) #xFFFFFF)))
    (declare (type s64 t64 p64 delta) (type u32 imm24))
    (emit-w (logior cond-bits imm24)))
  nil)

(defun emit-b (target)
  (declare (type u32 target))
  (emit-b-cond #xEA000000 target)
  nil)

(defun emit-bne (target)
  (declare (type u32 target))
  (emit-b-cond #x1A000000 target)
  nil)

(defun emit-mcr-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE000F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-mrc-p15 (rd crn crm opc2)
  (declare (type u32 rd crn crm opc2))
  (emit-w (logior #xEE100F10
                  (ash (logand crn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (ash (logand opc2 7) 5)
                  (logand crm #xF)))
  nil)

(defun emit-msr-cpsr-c (imm8)
  (declare (type u32 imm8))
  (emit-w (logior #xE321F000 (logand imm8 #xFF)))
  nil)

(defun emit-vmsr-fpexc (rt)
  (declare (type u32 rt))
  (emit-w (logior #xEEE80A10 (ash (logand rt #xF) 12)))
  nil)

(defun emit-vmov-s-from-r (sn rt)
  (declare (type u32 sn rt))
  (emit-w (logior #xEE000A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-r-from-s (rt sn)
  (declare (type u32 rt sn))
  (emit-w (logior #xEE100A10
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand rt #xF) 12)
                  (ash (logand sn 1) 7)))
  nil)

(defun emit-vmov-d-from-rr (dm rt rt2)
  (declare (type u32 dm rt rt2))
  (emit-w (logior #xEC400B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmov-rr-from-d (rt rt2 dm)
  (declare (type u32 rt rt2 dm))
  (emit-w (logior #xEC500B10
                  (ash (logand rt2 #xF) 16)
                  (ash (logand rt #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-vmla-f32 (sd sn sm)
  (declare (type u32 sd sn sm))
  (emit-w (logior #xEE000A00
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sn -1) #xF) 16)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sn 1) 7)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vsqrt-f32 (sd sm)
  (declare (type u32 sd sm))
  (emit-w (logior #xEEB10AC0
                  (ash (logand sd 1) 22)
                  (ash (logand (ash sd -1) #xF) 12)
                  (ash (logand sm 1) 5)
                  (logand (ash sm -1) #xF)))
  nil)

(defun emit-vdiv-f64 (dd dn dm)
  (declare (type u32 dd dn dm))
  (emit-w (logior #xEE800B00
                  (ash (logand dn #xF) 16)
                  (ash (logand dd #xF) 12)
                  (logand dm #xF)))
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-arm11-mmu-pica200-ppf-vfp-batch92 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (ttbr0        #x20000000)
        (l2-vec       #x20004000)
        (l2-alias     #x20005000)
        (pica-lista   #x20008000)
        (pica-listb   #x20008200)
        (psc1-buf     #x20010000)
        (sec-alias-pa #x20100000)
        (l2-alias-pa  #x20110000)
        (dabt1-pa     #x20200000)
        (dabt2-pa     #x20300000)
        (ppf-vram-dst #x18040000)
        (log-pa       #x1FF81000)
        (sec-alias-va #xC0000000)
        (l2-alias-va  #xD0000000)
        (dabt1-va     #xE1000000)
        (dabt2-va     #xE2000000)
        (pica-n       0)
        (a11-park     0))
    (declare (type u64 u0)
             (type u32 ttbr0 l2-vec l2-alias pica-lista pica-listb psc1-buf
                   sec-alias-pa l2-alias-pa dabt1-pa dabt2-pa ppf-vram-dst log-pa
                   sec-alias-va l2-alias-va dabt1-va dabt2-va pica-n a11-park))

    ;; Enable GIC SPIs for PSC1 (#x2D), PPF (#x2E), and PICA200 P3D (#x2F) on ARM11 Core 0
    (gic-enable-spi #x2D)
    (gic-enable-spi #x2E)
    (gic-enable-spi #x2F)

    ;; Zero FCRAM tables/buffers, AXI WRAM telemetry log, and destination VRAM window
    (lle-zero-range ttbr0 #x6000)
    (lle-zero-range pica-lista #x1000)
    (lle-zero-range psc1-buf #x1000)
    (lle-zero-range sec-alias-pa #x1000)
    (lle-zero-range l2-alias-pa #x1000)
    (lle-zero-range dabt1-pa #x1000)
    (lle-zero-range dabt2-pa #x1000)
    (dotimes (i 128)
      (lle-phys-write32 0 (+ log-pa (* i 4)) 0))
    (dotimes (i 64)
      (lle-phys-write32 0 (+ ppf-vram-dst (* i 4)) 0))

    ;; Seed DABT #1 target page sentinel
    (lle-phys-write32 0 dabt1-pa #x92DAB701)

    ;; Populate PICA200 Command List A (viewport, scissor, color/depth FB, jump to List B) + List B (P3D IRQ #x92)
    (setq pica-n 0)
    (setq pica-n (pica-emit pica-lista pica-n #x0032F000 (pica-hdr #x041 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x0033C800 (pica-hdr #x043 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x068 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x003F0000 (pica-hdr #x04D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x04E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000003 (pica-hdr #x065 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000000 (pica-hdr #x066 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x067 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x116 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x00000002 (pica-hdr #x117 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18100000 -3) (pica-hdr #x11C #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash #x18000000 -3) (pica-hdr #x11D #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n #x018F00EF (pica-hdr #x11E #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 2 (pica-hdr #x239 #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n (ash pica-listb -3) (pica-hdr #x23B #xF 0 0)))
    (setq pica-n (pica-emit pica-lista pica-n 1 (pica-hdr #x23D #xF 0 0)))
    (pica-emit pica-listb 0 #x00000092 (pica-hdr #x020 #xF 0 0))
    (pica-emit pica-listb 1 #x00000092 (pica-hdr #x010 #xF 0 0))

    ;; Build ARM11 VMSA L1 + L2 Page Tables:
    ;; - Identity sections (Domain 1 Client, AP=1 Priv RW -> #x...00422):
    ;;   AXI WRAM (#x1FF), FCRAM (#x200..#x203), VRAM (#x180..#x185), GPU MMIO (#x104), GIC (#x17E)
    (lle-phys-write32 0 (+ ttbr0 (ash #x1FF 2)) #x1FF00422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x200 2)) #x20000422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x201 2)) #x20100422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x202 2)) #x20200422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x203 2)) #x20300422)
    (dotimes (m 6)
      (lle-phys-write32 0 (+ ttbr0 (ash (+ #x180 m) 2))
                        (logior (ash (+ #x180 m) 20) #x00422)))
    (lle-phys-write32 0 (+ ttbr0 (ash #x104 2)) #x10400422)
    (lle-phys-write32 0 (+ ttbr0 (ash #x17E 2)) #x17E00422)
    ;; - Virtual aliases & fault entries:
    ;;   #xC00 -> L1 Section alias to PA #x20100000 (Dom 1, AP=1)
    ;;   #xD00 -> L2 Coarse table l2-alias (Dom 1) -> Entry 0 maps VA #xD0000000 -> PA #x20110000 (AP=1)
    ;;   #xE10 -> 0 (UNMAPPED -> Section Translation Fault DFSR=#x00000005)
    ;;   #xE20 -> L1 Section to PA #x20300000 in Domain 2 (#x20300442 -> Section Domain Fault DFSR=#x00000829)
    ;;   #xFFF -> L2 Coarse table l2-vec (Dom 1) -> Entry #xF0 maps VA #xFFFF0000 -> PA #x1FFF4000 (HIVECS)
    (lle-phys-write32 0 (+ ttbr0 (ash #xC00 2)) (logior sec-alias-pa #x00422))
    (lle-phys-write32 0 (+ ttbr0 (ash #xD00 2)) (logior l2-alias (ash 1 5) 1))
    (lle-phys-write32 0 (+ ttbr0 (ash #xE10 2)) 0)
    (lle-phys-write32 0 (+ ttbr0 (ash #xE20 2)) (logior dabt2-pa #x00442))
    (lle-phys-write32 0 (+ ttbr0 (ash #xFFF 2)) (logior l2-vec (ash 1 5) 1))
    (lle-phys-write32 0 (+ l2-alias (ash 0 2)) (logior l2-alias-pa #x12))
    (lle-phys-write32 0 (+ l2-vec (ash #xF0 2)) (logior #x1FFF4000 #x12))

    ;; ---- Assemble ARM11 High Vector Table at PA #x1FFF4000 (VA #xFFFF0000) ----
    (setq *emit-arm9* 0 *emit-lit* #x1FFF4300)
    (setq *emit-pc* #x1FFF4010) (emit-b #x1FFF4040) ; DABT -> #xFFFF0040
    (setq *emit-pc* #x1FFF4018) (emit-b #x1FFF4100) ; IRQ  -> #xFFFF0100

    ;; DABT Handler at PA #x1FFF4040 (VA #xFFFF0040):
    (setq *emit-pc* #x1FFF4040)
    (emit-w #xE92D003F)              ; STMFD sp!, {r0-r5}
    (emit-mrc-p15 0 5 0 0)           ; r0 = DFSR (c5, c0, 0)
    (emit-mrc-p15 1 6 0 0)           ; r1 = FAR  (c6, c0, 0)
    (emit-lit 2 log-pa)
    (emit-ldr 3 2 #x10)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x10)              ; log[0x10] = dabt_count
    (emit-and-imm 4 0 #x0F)
    (emit-cmp-imm 4 5)               ; Section Translation Fault?
    (let ((bne-dom *emit-pc*))
      (declare (type u32 bne-dom))
      (emit-w 0)                     ; placeholder for BNE dom_fault
      ;; DABT #1: Unmapped L1 Section (#xE1000000 -> PA #x20200000, Dom 1, AP=1)
      (emit-str 0 2 #x14)            ; log[0x14] = dabt1_dfsr (#x00000005)
      (emit-str 1 2 #x18)            ; log[0x18] = dabt1_far  (#xE1000000)
      (emit-lit 4 (+ ttbr0 (ash #xE10 2)))
      (emit-lit 5 (logior dabt1-pa #x00422))
      (emit-str 5 4 0)
      (let ((b-done *emit-pc*))
        (declare (type u32 b-done))
        (emit-w 0)                   ; placeholder for B dabt_done
        (let ((dom-pc *emit-pc*))
          (declare (type u32 dom-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* bne-dom)
            (emit-bne dom-pc)
            (setq *emit-pc* saved))
          ;; DABT #2: L1 Section Domain Fault (Dom 2 write -> upgrade DACR to #x17)
          (emit-str 0 2 #x1C)        ; log[0x1C] = dabt2_dfsr (#x00000829)
          (emit-str 1 2 #x20)        ; log[0x20] = dabt2_far  (#xE2000000)
          (emit-mov 5 #x17)          ; Dom0=Manager(3), Dom1=Client(1), Dom2=Client(1)
          (emit-mcr-p15 5 3 0 0)     ; DACR = #x00000017
          (let ((done-pc *emit-pc*))
            (declare (type u32 done-pc))
            (let ((saved *emit-pc*))
              (declare (type u32 saved))
              (setq *emit-pc* b-done)
              (emit-b done-pc)
              (setq *emit-pc* saved))
            (emit-mov 0 0)
            (emit-mcr-p15 0 8 7 0)   ; TLBIALL
            (emit-w #xE8BD003F)      ; LDMFD sp!, {r0-r5}
            (emit-w #xE25EF008)))))  ; SUBS pc, lr, #8

    ;; IRQ Handler at PA #x1FFF4100 (VA #xFFFF0100):
    (setq *emit-pc* #x1FFF4100)
    (emit-w #xE92D403F)              ; STMFD sp!, {r0-r5, lr}
    (emit-lit 4 #x17E00100)          ; GICC base
    (emit-ldr 0 4 #x0C)              ; r0 = GICC_IAR
    (emit-lit 2 log-pa)
    (emit-ldr 3 2 #x3C)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x3C)              ; log[0x3C] = irq_count
    ;; Dispatch SPI #x2F (P3D), #x2D (PSC1), #x2E (PPF)
    (emit-cmp-imm 0 #x2F)
    (let ((bne-psc1 *emit-pc*))
      (declare (type u32 bne-psc1))
      (emit-w 0)
      (emit-lit 3 #x10401044)
      (emit-mov 5 1)
      (emit-str 5 3 0)               ; clear P3D IRQ latch bit 5 + SPI #x2F
      (emit-str 0 2 #x30)            ; log[0x30] = #x2F
      (let ((b-eoi1 *emit-pc*))
        (declare (type u32 b-eoi1))
        (emit-w 0)
        (let ((psc1-pc *emit-pc*))
          (declare (type u32 psc1-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* bne-psc1)
            (emit-bne psc1-pc)
            (setq *emit-pc* saved))
          (emit-cmp-imm 0 #x2D)
          (let ((bne-ppf *emit-pc*))
            (declare (type u32 bne-ppf))
            (emit-w 0)
            (emit-lit 3 #x1040002C)
            (emit-mov 5 0)
            (emit-str 5 3 0)         ; clear PSC1 IRQ latch bit 1 + SPI #x2D
            (emit-str 0 2 #x34)      ; log[0x34] = #x2D
            (let ((b-eoi2 *emit-pc*))
              (declare (type u32 b-eoi2))
              (emit-w 0)
              (let ((ppf-pc *emit-pc*))
                (declare (type u32 ppf-pc))
                (let ((saved *emit-pc*))
                  (declare (type u32 saved))
                  (setq *emit-pc* bne-ppf)
                  (emit-bne ppf-pc)
                  (setq *emit-pc* saved))
                (emit-cmp-imm 0 #x2E)
                (let ((bne-eoi *emit-pc*))
                  (declare (type u32 bne-eoi))
                  (emit-w 0)
                  (emit-lit 3 #x10400C18)
                  (emit-mov 5 0)
                  (emit-str 5 3 0)   ; clear PPF IRQ latch bit 4 + SPI #x2E
                  (emit-str 0 2 #x38) ; log[0x38] = #x2E
                  (let ((eoi-pc *emit-pc*))
                    (declare (type u32 eoi-pc))
                    (let ((saved *emit-pc*))
                      (declare (type u32 saved))
                      (setq *emit-pc* b-eoi1) (emit-b eoi-pc)
                      (setq *emit-pc* b-eoi2) (emit-b eoi-pc)
                      (setq *emit-pc* bne-eoi) (emit-bne eoi-pc)
                      (setq *emit-pc* saved))
                    (emit-str 0 4 #x10) ; GICC_EOIR = r0
                    (emit-w #xE8BD403F) ; LDMFD sp!, {r0-r5, lr}
                    (emit-w #xE25EF004))))))))) ; SUBS pc, lr, #4

    ;; ---- Assemble ARM11 Core 0 Live Main Program at #x1FF80000 (literal pool #x1FF80600) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80000 *emit-lit* #x1FF80600)
    (emit-lit 10 log-pa)             ; r10 = telemetry log base (#x1FF81000)

    ;; 1) Enable VFPv2 (CPACR CP10/CP11 full access + FPEXC.EN=1)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)           ; CPACR
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)              ; FPEXC.EN = 1

    ;; 2) Configure CP15 VMSA MMU + ASID + DACR + HIVECS and unmask IRQs
    (emit-mov 0 0)
    (emit-mcr-p15 0 2 0 2)           ; TTBCR = 0
    (emit-lit 0 ttbr0)
    (emit-mcr-p15 0 2 0 0)           ; TTBR0 = #x20000000
    (emit-mov 0 #x07)
    (emit-mcr-p15 0 3 0 0)           ; DACR = #x00000007 (Dom0=Mgr, Dom1=Client, Dom2=NoAccess)
    (emit-lit 0 #x0000925A)
    (emit-mcr-p15 0 13 0 1)          ; CONTEXTIDR = #x0000925A (ASID=#x5A)
    (emit-mov 0 0)
    (emit-mcr-p15 0 8 7 0)           ; TLBIALL
    (emit-lit 0 #x00052079)          ; SCTLR: M=1, V=1 (HIVECS)
    (emit-mcr-p15 0 1 0 0)
    (emit-mrc-p15 0 13 0 1)          ; read back CONTEXTIDR
    (emit-str 0 10 #x00)             ; log[0x00] = #x0000925A
    (emit-msr-cpsr-c #x53)           ; SVC mode, FIQ masked, IRQ UNMASKED (I=0)

    ;; 3) Verify L1 Section & L2 Small Page virtual alias translation
    (emit-lit 4 (+ sec-alias-va #x100))
    (emit-lit 5 (+ sec-alias-pa #x100))
    (emit-lit 0 #x92A11A50)
    (emit-str 0 4 0)                 ; write via VA #xC0000100
    (emit-ldr 1 5 0)                 ; read back via PA #x20100100
    (emit-str 1 10 #x04)             ; log[0x04] = #x92A11A50

    (emit-lit 4 (+ l2-alias-va #x40))
    (emit-lit 5 (+ l2-alias-pa #x40))
    (emit-lit 0 #x9222CAFE)
    (emit-str 0 4 0)                 ; write via VA #xD0000040
    (emit-ldr 1 5 0)                 ; read back via PA #x20110040
    (emit-str 1 10 #x08)             ; log[0x08] = #x9222CAFE

    ;; 4) Trigger DABT #1 (Unmapped L1 Section Read -> recovers & loads #x92DAB701)
    (emit-lit 4 dabt1-va)
    (emit-ldr 0 4 0)
    (emit-str 0 10 #x0C)             ; log[0x0C] = #x92DAB701

    ;; 5) Trigger DABT #2 (Domain-2 L1 Section Write -> upgrades DACR to #x17 & writes #x92D0AA22)
    (emit-lit 4 dabt2-va)
    (emit-lit 0 #x92D0AA22)
    (emit-str 0 4 0)
    (emit-lit 5 dabt2-pa)
    (emit-ldr 1 5 0)
    (emit-str 1 10 #x24)             ; log[0x24] = #x92D0AA22
    (emit-mrc-p15 0 3 0 0)
    (emit-str 0 10 #x28)             ; log[0x28] = upgraded DACR (#x00000017)

    ;; 6) Live PICA200 GPU Command List (#x104018E0..#x104018F0) -> live P3D IRQ (SPI #x2F)
    (emit-lit 4 #x10401800)
    (emit-mov 0 pica-n)
    (emit-str 0 4 #xE0)              ; CMDBUF_SIZE0 = pica-n
    (emit-lit 0 (ash pica-lista -3))
    (emit-str 0 4 #xE8)              ; CMDBUF_ADDR0 = pica-lista >> 3
    (emit-mov 0 1)
    (emit-str 0 4 #xF0)              ; CMDBUF_TRIGGER0 = 1 -> raises SPI #x2F -> caught by IRQ handler
    ;; Read back PICA200 state registers written by Command List A & B
    (emit-lit 4 #x10401000)
    (emit-ldr 0 4 (* #x041 4))       ; viewport half-width (#x0032F000)
    (emit-str 0 10 #x40)             ; log[0x40]
    (emit-ldr 0 4 (* #x11D 4))       ; color FB addr (#x18000000 >> 3 = #x03000000)
    (emit-str 0 10 #x44)             ; log[0x44]
    (emit-ldr 0 4 (* #x020 4))       ; IRQ_COMPARE (#x00000092)
    (emit-str 0 10 #x48)             ; log[0x48]

    ;; 7) Live PSC1 MemoryFill (#x10400020..#x1040002C) -> 8x8 RGBA8 (#xA86C58FF) + SPI #x2D
    (emit-lit 4 #x10400000)
    (emit-lit 0 (ash psc1-buf -3))
    (emit-str 0 4 #x20)              ; PSC1 start
    (emit-lit 0 (ash (+ psc1-buf 256) -3))
    (emit-str 0 4 #x24)              ; PSC1 end (256 bytes = 64 RGBA8 pixels)
    (emit-lit 0 #xA86C58FF)
    (emit-str 0 4 #x28)              ; PSC1 fill value (R=#xA8, G=#x6C, B=#x58, A=#xFF)
    (emit-lit 0 #x00000201)
    (emit-str 0 4 #x2C)              ; PSC1 32-bit trigger -> raises SPI #x2D -> caught by IRQ handler
    (emit-lit 5 psc1-buf)
    (emit-ldr 0 5 #x00)
    (emit-str 0 10 #x4C)             ; log[0x4C] = psc1_buf[0] (#xA86C58FF)
    (emit-ldr 0 5 #xFC)
    (emit-str 0 10 #x50)             ; log[0x50] = psc1_buf[0xFC] (#xA86C58FF)

    ;; 8) Live PPF DisplayTransfer (#x10400C00..#x10400C18) -> 8x8 linear RGBA8->RGB565 (#xAB6B) into VRAM + SPI #x2E
    (emit-lit 4 #x10400C00)
    (emit-lit 0 (ash psc1-buf -3))
    (emit-str 0 4 #x00)              ; PPF input PA >> 3
    (emit-lit 0 (ash ppf-vram-dst -3))
    (emit-str 0 4 #x04)              ; PPF output VRAM PA >> 3
    (emit-lit 0 #x00080008)
    (emit-str 0 4 #x08)              ; PPF outsize = 8x8
    (emit-str 0 4 #x0C)              ; PPF insize  = 8x8
    (emit-lit 0 #x00002022)          ; linear=1, no-swizzle=1, in-fmt=0(RGBA8), out-fmt=2(RGB565)
    (emit-str 0 4 #x10)              ; PPF flags
    (emit-mov 0 1)
    (emit-str 0 4 #x18)              ; PPF trigger -> raises SPI #x2E -> caught by IRQ handler
    ;; Verify destination VRAM pixels on-CPU (two RGB565 #xAB6B pixels per 32-bit word = #xAB6BAB6B)
    (emit-lit 5 ppf-vram-dst)
    (emit-ldr 0 5 #x00)
    (emit-str 0 10 #x54)             ; log[0x54] = vram[0x00] (#xAB6BAB6B)
    (emit-ldr 0 5 #x7C)
    (emit-str 0 10 #x58)             ; log[0x58] = vram[0x7C] (#xAB6BAB6B)
    (emit-ldr 0 5 #x80)
    (emit-str 0 10 #x5C)             ; log[0x5C] = vram[0x80] (0, untouched past 128B)

    ;; 9) Live VFPv2 FP32 & FP64 arithmetic (FMACS / FSQRTS / FDIVD)
    ;; FMACS (VMLA.F32): s2 = 3.25f + (1.5f * 2.5f) = 7.0f (#x40E00000)
    (emit-lit 0 #x3FC00000)          ; 1.5f
    (emit-lit 1 #x40200000)          ; 2.5f
    (emit-lit 2 #x40500000)          ; 3.25f
    (emit-vmov-s-from-r 0 0)
    (emit-vmov-s-from-r 1 1)
    (emit-vmov-s-from-r 2 2)
    (emit-vmla-f32 2 0 1)
    (emit-vmov-r-from-s 0 2)
    (emit-str 0 10 #x60)             ; log[0x60] = #x40E00000 (7.0f)

    ;; FSQRTS (VSQRT.F32): s4 = sqrt(20.25f) = 4.5f (#x40900000)
    (emit-lit 0 #x41A20000)          ; 20.25f
    (emit-vmov-s-from-r 3 0)
    (emit-vsqrt-f32 4 3)
    (emit-vmov-r-from-s 0 4)
    (emit-str 0 10 #x64)             ; log[0x64] = #x40900000 (4.5f)

    ;; FDIVD (VDIV.F64): d6 = 1.0 / 3.0 = #x3FD55555_55555555
    (emit-mov 0 0)                   ; lo(1.0) = #x00000000
    (emit-lit 1 #x3FF00000)          ; hi(1.0) = #x3FF00000
    (emit-vmov-d-from-rr 4 0 1)      ; d4 = 1.0
    (emit-lit 1 #x40080000)          ; hi(3.0) = #x40080000 (r0 still 0)
    (emit-vmov-d-from-rr 5 0 1)      ; d5 = 3.0
    (emit-vdiv-f64 6 4 5)            ; d6 = 1.0 / 3.0
    (emit-vmov-rr-from-d 0 1 6)      ; r0 = lo (#x55555555), r1 = hi (#x3FD55555)
    (emit-str 0 10 #x68)             ; log[0x68] = #x55555555
    (emit-str 1 10 #x6C)             ; log[0x6C] = #x3FD55555

    (setq a11-park *emit-pc*)
    (emit-park)

    ;; Park ARM9 cleanly (halted)
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000100)
    (emit-park)

    ;; Configure ARM11 Core 0 (SVC mode + SVC/ABT/IRQ stacks) and halted ARM9
    (setf (arm-pc *arm11-0*) #x1FF80000
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x08000000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)
    (arm-set-mode-r13 *arm11-0* +mode-svc+ #x1FFF2000)
    (arm-set-mode-r13 *arm11-0* +mode-abt+ #x1FFF3000)
    (arm-set-mode-r13 *arm11-0* +mode-irq+ #x1FFF3800)
    (setq *bus-master* 0)

    ;; Step live ARM11 Core 0 execution
    (dotimes (i 350) (lle-step))

    ;; 1) ARM11 Core 0 cleanly parked with MMU, HIVECS, ASID, DACR, VFPv2, and IRQs unmasked
    (check-eq 1  (arm-pc *arm11-0*) a11-park)
    (check-eq 2  (arm-halted *arm11-0*) 0)
    (check-eq 3  (logand (arm-cpsr *arm11-0*) #xDF) #x53)
    (check-eq 4  (logand (aref (arm-cp15 *arm11-0*) +cp15-control+) #x2001) #x2001)
    (check-eq 5  (arm-vbase *arm11-0*) #xFFFF0000)
    (check-eq 6  (aref (arm-cp15 *arm11-0*) +cp15-contextid+) #x0000925A)
    (check-eq 7  (aref (arm-cp15 *arm11-0*) +cp15-dacr+) #x00000017)
    (check-eq 8  (aref (arm-cp15 *arm11-0*) +cp15-cpacr+) #x00F00000)
    (check-eq 9  (arm-fpexc *arm11-0*) #x40000000)

    ;; 2) CP15 MMU alias translation + Data Abort #1 (Section Translation) & #2 (Section Domain) recovery
    (check-eq 10 (lle-phys-read32 0 (+ log-pa #x00)) #x0000925A) ; CONTEXTIDR readback
    (check-eq 11 (lle-phys-read32 0 (+ log-pa #x04)) #x92A11A50) ; L1 Section VA alias -> PA readback
    (check-eq 12 (lle-phys-read32 0 (+ sec-alias-pa #x100)) #x92A11A50)
    (check-eq 13 (lle-phys-read32 0 (+ log-pa #x08)) #x9222CAFE) ; L2 Small Page VA alias -> PA readback
    (check-eq 14 (lle-phys-read32 0 (+ l2-alias-pa #x40)) #x9222CAFE)
    (check-eq 15 (lle-phys-read32 0 (+ log-pa #x0C)) #x92DAB701) ; Post-DABT #1 recovered load
    (check-eq 16 (lle-phys-read32 0 (+ log-pa #x10)) 2)          ; dabt_count == 2
    (check-eq 17 (lle-phys-read32 0 (+ log-pa #x14)) #x00000005) ; DABT #1 DFSR (Section Translation Read)
    (check-eq 18 (lle-phys-read32 0 (+ log-pa #x18)) #xE1000000) ; DABT #1 FAR
    (check-eq 19 (lle-phys-read32 0 (+ log-pa #x1C)) #x00000829) ; DABT #2 DFSR (Dom2 Section Domain Write)
    (check-eq 20 (lle-phys-read32 0 (+ log-pa #x20)) #xE2000000) ; DABT #2 FAR
    (check-eq 21 (lle-phys-read32 0 (+ log-pa #x24)) #x92D0AA22) ; Post-DABT #2 recovered write readback
    (check-eq 22 (lle-phys-read32 0 dabt2-pa)        #x92D0AA22)
    (check-eq 23 (lle-phys-read32 0 (+ log-pa #x28)) #x00000017) ; Upgraded DACR readback

    ;; 3) Live GIC IRQ delivery for P3D (#x2F), PSC1 (#x2D), and PPF (#x2E)
    (check-eq 24 (lle-phys-read32 0 (+ log-pa #x30)) #x0000002F) ; P3D IRQ caught
    (check-eq 25 (lle-phys-read32 0 (+ log-pa #x34)) #x0000002D) ; PSC1 IRQ caught
    (check-eq 26 (lle-phys-read32 0 (+ log-pa #x38)) #x0000002E) ; PPF IRQ caught
    (check-eq 27 (lle-phys-read32 0 (+ log-pa #x3C)) 3)          ; irq_count == 3

    ;; 4) Live PICA200 Command List state verification
    (check-eq 28 (lle-phys-read32 0 (+ log-pa #x40)) #x0032F000) ; Viewport half-width
    (check-eq 29 (lle-phys-read32 0 (+ log-pa #x44)) #x03000000) ; Color FB addr (#x18000000 >> 3)
    (check-eq 30 (lle-phys-read32 0 (+ log-pa #x48)) #x00000092) ; List B IRQ_COMPARE

    ;; 5) Live PSC1 MemoryFill + PPF DisplayTransfer (RGBA8 -> RGB565) VRAM verification
    (check-eq 31 (lle-phys-read32 0 (+ log-pa #x4C)) #xA86C58FF) ; PSC1 start word
    (check-eq 32 (lle-phys-read32 0 (+ log-pa #x50)) #xA86C58FF) ; PSC1 end word
    (check-eq 33 (lle-phys-read32 0 (+ log-pa #x54)) #xAB6BAB6B) ; VRAM first 2 RGB565 pixels (on-CPU)
    (check-eq 34 (lle-phys-read32 0 (+ log-pa #x58)) #xAB6BAB6B) ; VRAM last 2 RGB565 pixels (on-CPU)
    (check-eq 35 (lle-phys-read32 0 (+ log-pa #x5C)) #x00000000) ; VRAM guard word untouched
    (check-eq 36 (lle-phys-read32 0 (+ ppf-vram-dst #x00)) #xAB6BAB6B)
    (check-eq 37 (lle-phys-read32 0 (+ ppf-vram-dst #x7C)) #xAB6BAB6B)

    ;; 6) Live VFPv2 FP32/FP64 exact IEEE-754 bit patterns
    (check-eq 38 (lle-phys-read32 0 (+ log-pa #x60)) #x40E00000) ; FMACS: 3.25f + 1.5f*2.5f = 7.0f
    (check-eq 39 (lle-phys-read32 0 (+ log-pa #x64)) #x40900000) ; FSQRTS: sqrt(20.25f) = 4.5f
    (check-eq 40 (lle-phys-read32 0 (+ log-pa #x68)) #x55555555) ; FDIVD: lo(1.0 / 3.0)
    (check-eq 41 (lle-phys-read32 0 (+ log-pa #x6C)) #x3FD55555) ; FDIVD: hi(1.0 / 3.0)

    ;; 7) Clean final state: zero faults, zero GPU IRQ latch, zero IRQ lines, GICC_IAR == 1023, zero unmapped
    (check-eq 42 *lle-fault* 0)
    (check-eq 43 *gpu-irq-latch* 0)
    (check-eq 44 (arm-irq-line *arm11-0*) 0)
    (check-eq 45 (arm-irq-line *arm9*) 0)
    (setq *bus-master* 0)
    (check-eq 46 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 47 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-arm11-mmu-pica200-ppf-vfp-batch92)
  (when (/= *fail* 0)
    (error "ctr_lle_live_arm11_mmu_pica200_ppf_vfp_batch92 failed"))
  (say 0 "ctr_lle_live_arm11_mmu_pica200_ppf_vfp_batch92: PASS")
  nil)

(main)
