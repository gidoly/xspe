;;;; coupled_arm9_mpu_tcm_fault_pxi.lisp - Batch 58 live coupled ARM946E-S MPU (CP15 Protection Unit
;;;;   Regions + DABT/PABT Permission Fault Recovery) + ITCM/DTCM (#x00000000/#xFFF00000) + PXI -> ARM11:
;;;;   - ARM9 starts in WRAM (#x08000000) with ITCM/DTCM/MPU disabled, then actively configures via CP15 MCR:
;;;;       * ITCM (c9,c1,1 = #x00000024: [0, 128 MiB)), DTCM (c9,c1,0 = #xFFF0000A: [#xFFF00000, 16 KiB))
;;;;       * MPU Regions 0..6 (c6, c0..c6, 0):
;;;;           r0: 4 GiB background deny (#x0000003F)
;;;;           r1: 64 KiB ITCM (#x0000001F) — Data RW, Inst RW
;;;;           r2: 1 MiB ARM9 WRAM (#x08000027) — Data RW, Inst RW
;;;;           r3: 64 KiB ARM9 IO (#x1000001F) — Data RW, Inst NX
;;;;           r4: 16 KiB DTCM (#xFFF0001B) — Data RW, Inst NX
;;;;           r5: 4 KiB RO WRAM page (#x08002017) — Data Priv-RO (AP=5), Inst NX -> triggers DABT on write
;;;;           r6: 4 KiB NX ITCM page (#x00001017) — Data RW, Inst NX (AP=0) -> triggers PABT on fetch
;;;;       * Extended Data AP (c5,c0,2 = #x03533330) & Extended Inst AP (c5,c0,3 = #x00000330)
;;;;       * Enables ITCM (bit 18), DTCM (bit 16), and MPU (bit 0) via SCTLR (c1,c0,0 = #x00050079, V=0).
;;;;   - ARM9 sets SP = #xFFF03000 (DTCM), reads/writes DTCM data, and executes an ITCM subroutine (#x00000200)
;;;;     that uses the DTCM stack (STMFD/LDMFD) and computes #x58D70001 + #x10 = #x58D70011.
;;;;   - ARM9 calls NX ITCM Region 6 (#x00001000) -> triggers live ARM9 PABT (#x0000000C) -> PABT handler in
;;;;     ITCM upgrades c5,c0,3 to grant Region 6 execute permission (#x03000330) and resumes via SUBS pc, lr, #4
;;;;     -> callee executes and returns #x58D70031.
;;;;   - ARM9 reads RO Region 5 (#x08002000 = #x11223344), then writes #x58D70031 to #x08002000 -> triggers live
;;;;     ARM9 DABT (#x00000010) -> DABT handler upgrades c5,c0,2 Region 5 AP 5->3 (#x03333330) and resumes via
;;;;     SUBS pc, lr, #8 -> retried store succeeds!
;;;;   - ARM9 forwards #x58D70031 to ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (#x58, pulsing GIC SPI #x50 to wake
;;;;     ARM11 from WFI); ARM11 acks GIC, verifies #x58D70031, and ACKs #x58D700A9 + sync #xA9 over PXI11->9.
;;;;   - Verifies clean final state: both CPUs parked, *lle-fault* == 0, arm-irq-line == 0 on both CPUs,
;;;;     GICC_IAR == 1023, and *lle-unmapped* == u0.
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

(defun gic-enable-core-id (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (ash 1 core)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* (arm11-core-master core))
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (when (>= id 32)
      (lle-write32 0 (+ #x17E01800 tw)
                   (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb))))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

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

(defun emit-add-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-sub-imm (rd rn imm8)
  (declare (type u32 rd rn imm8))
  (emit-w (logior #xE2400000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand imm8 #xFF)))
  nil)

(defun emit-orr-reg (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand rm #xF)))
  nil)

(defun emit-cmp-reg (rn rm)
  (declare (type u32 rn rm))
  (emit-w (logior #xE1500000 (ash (logand rn #xF) 16) (logand rm #xF)))
  nil)

(defun emit-tst-imm12 (rn imm12)
  (declare (type u32 rn imm12))
  (emit-w (logior #xE3100000 (ash (logand rn #xF) 16) (logand imm12 #xFFF)))
  nil)

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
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

(defun emit-blx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-bx (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF10 (logand rm #xF)))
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

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-coupled-arm9-mpu-tcm-fault-pxi ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (dtcm-log      #xFFF00000)
        (ro-page       #x08002000)
        (itcm-fn1      #x00000200)
        (itcm-nx-fn    #x00001000)
        (arm11-log     #x1FF80400)
        (dabt-store-pc 0)
        (a9-park       0)
        (a11-park      0))
    (declare (type u64 u0)
             (type u32 dtcm-log ro-page itcm-fn1 itcm-nx-fn arm11-log
                   dabt-store-pc a9-park a11-park))

    ;; Enable GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; Seed RO-protected WRAM page sentinel before MPU enable
    (lle-phys-write32 1 (+ ro-page #x00) #x11223344)
    (lle-phys-write32 1 (+ ro-page #x04) 0)

    ;; Zero ARM11 result log
    (dotimes (i 8)
      (lle-phys-write32 0 (+ arm11-log (* i 4)) 0))

    ;; ---- Stage ARM9 ITCM vector table + handlers + ITCM subroutines ----
    ;; (ITCM is enabled right after lle-reset so lle-phys-write32 writes directly into +arm9-itcm+)
    (setq *emit-arm9* 1 *emit-lit* #x00000300)
    (setq *emit-pc* #x0000000C) (emit-b #x00000080) ; PABT vector -> #x00000080
    (setq *emit-pc* #x00000010) (emit-b #x00000100) ; DABT vector -> #x00000100

    ;; ARM9 PABT Handler at ITCM #x00000080:
    ;;   Saves {r0-r4} onto DTCM SP_abt, logs pabt_count & LR_abt-4, upgrades Region 6 Inst AP
    ;;   (c5,c0,3) to RW/Exec (#x03000330), restores {r0-r4}, and resumes via SUBS pc, lr, #4.
    (setq *emit-pc* #x00000080)
    (emit-w #xE92D001F)              ; STMFD sp!, {r0-r4}
    (emit-lit 2 dtcm-log)
    (emit-ldr 3 2 #x08)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x08)              ; dtcm-log[0x08] = pabt_count
    (emit-sub-imm 1 14 4)            ; r1 = LR_abt - 4 (#x00001000)
    (emit-str 1 2 #x0C)              ; dtcm-log[0x0C] = pabt_pc
    (emit-mrc-p15 0 5 0 3)           ; r0 = Ext Inst AP (c5,c0,3 = #x00000330)
    (emit-lit 4 #x03000000)          ; Region 6 AP = 3 (RW/Exec)
    (emit-orr-reg 0 0 4)
    (emit-mcr-p15 0 5 0 3)           ; upgrade Ext Inst AP -> #x03000330
    (emit-w #xE8BD001F)              ; LDMFD sp!, {r0-r4}
    (emit-w #xE25EF004)              ; SUBS pc, lr, #4

    ;; ARM9 DABT Handler at ITCM #x00000100:
    ;;   Saves {r0-r4} onto DTCM SP_abt, logs dabt_count, LR_abt-8, & old c5,c0,2 (#x03533330),
    ;;   upgrades Region 5 Data AP (c5,c0,2) from 5 (Priv RO) -> 3 (RW/RW -> #x03333330),
    ;;   restores {r0-r4}, and resumes via SUBS pc, lr, #8.
    (setq *emit-pc* #x00000100)
    (emit-w #xE92D001F)              ; STMFD sp!, {r0-r4}
    (emit-lit 2 dtcm-log)
    (emit-ldr 3 2 #x10)
    (emit-add-imm 3 3 1)
    (emit-str 3 2 #x10)              ; dtcm-log[0x10] = dabt_count
    (emit-sub-imm 1 14 8)            ; r1 = LR_abt - 8 (faulting STR PC)
    (emit-str 1 2 #x14)              ; dtcm-log[0x14] = dabt_pc
    (emit-mrc-p15 0 5 0 2)           ; r0 = old Ext Data AP (#x03533330)
    (emit-str 0 2 #x18)              ; dtcm-log[0x18] = pre-upgrade c5,c0,2
    (emit-lit 0 #x03333330)          ; Region 5 AP = 3 (RW/RW)
    (emit-mcr-p15 0 5 0 2)           ; upgrade Ext Data AP -> #x03333330
    (emit-w #xE8BD001F)              ; LDMFD sp!, {r0-r4}
    (emit-w #xE25EF008)              ; SUBS pc, lr, #8

    ;; ARM9 ITCM Subroutine 1 at #x00000200 (exercises ITCM execution + DTCM stack/data):
    ;;   STMFD sp!, {r4, lr}
    ;;   LDR r4, [r1] ; r1 = dtcm-log (#xFFF00000) -> #x58D70001
    ;;   ADD r0, r4, #0x10 ; -> #x58D70011
    ;;   STR r0, [r1, #4]  ; dtcm-log[0x04] = #x58D70011
    ;;   LDMFD sp!, {r4, pc}
    (setq *emit-pc* itcm-fn1)
    (emit-w #xE92D4010)              ; STMFD sp!, {r4, lr}
    (emit-ldr 4 1 #x00)
    (emit-add-imm 0 4 #x10)
    (emit-str 0 1 #x04)
    (emit-w #xE8BD8010)              ; LDMFD sp!, {r4, pc}

    ;; ARM9 ITCM NX-protected Subroutine 2 at #x00001000 (Region 6):
    ;;   ADD r0, r0, #0x20 ; #x58D70011 + #x20 = #x58D70031
    ;;   BX lr
    (setq *emit-pc* itcm-nx-fn)
    (emit-add-imm 0 0 #x20)
    (emit-bx 14)

    ;; ---- Assemble live ARM9 Main Program in WRAM at #x08000000 (literal pool #x08000300) ----
    (setq *emit-arm9* 1 *emit-pc* #x08000000 *emit-lit* #x08000300)
    ;; 1) Configure ITCM (c9,c1,1) and DTCM (c9,c1,0)
    (emit-lit 0 #x00000024)          ; ITCM: base 0, size code 18 (128 MiB window)
    (emit-mcr-p15 0 9 1 1)
    (emit-lit 0 #xFFF0000A)          ; DTCM: base #xFFF00000, size code 5 (16 KiB)
    (emit-mcr-p15 0 9 1 0)
    ;; 2) Configure CP15 MPU Protection Unit Regions 0..6 (c6, c0..c6, 0)
    (emit-lit 0 #x0000003F) (emit-mcr-p15 0 6 0 0) ; r0: 4 GiB background deny
    (emit-lit 0 #x0000001F) (emit-mcr-p15 0 6 1 0) ; r1: 64 KiB ITCM (#x00000000)
    (emit-lit 0 #x08000027) (emit-mcr-p15 0 6 2 0) ; r2: 1 MiB ARM9 WRAM (#x08000000)
    (emit-lit 0 #x1000001F) (emit-mcr-p15 0 6 3 0) ; r3: 64 KiB ARM9 IO (#x10000000)
    (emit-lit 0 #xFFF0001B) (emit-mcr-p15 0 6 4 0) ; r4: 16 KiB DTCM (#xFFF00000)
    (emit-lit 0 #x08002017) (emit-mcr-p15 0 6 5 0) ; r5: 4 KiB RO WRAM page (#x08002000)
    (emit-lit 0 #x00001017) (emit-mcr-p15 0 6 6 0) ; r6: 4 KiB NX ITCM page (#x00001000)
    ;; 3) Configure Extended Data AP (c5,c0,2) and Extended Inst AP (c5,c0,3)
    (emit-lit 0 #x03533330) (emit-mcr-p15 0 5 0 2) ; r5=5 (Priv RO), r1..r4,r6=3 (RW), r0=0
    (emit-lit 0 #x00000330) (emit-mcr-p15 0 5 0 3) ; r1,r2=3 (Exec), r6=0 (NX), rest=0
    ;; 4) Enable ITCM (bit 18), DTCM (bit 16), and MPU (bit 0) in SCTLR (V=0 -> vectors in ITCM)
    (emit-lit 0 #x00050079)
    (emit-mcr-p15 0 1 0 0)
    ;; 5) Set SP in DTCM (#xFFF03000), write initial DTCM datum, and call ITCM helper (#x00000200)
    (emit-lit 13 #xFFF03000)
    (emit-lit 1 dtcm-log)
    (emit-lit 0 #x58D70001)
    (emit-str 0 1 #x00)              ; dtcm-log[0x00] = #x58D70001
    (emit-lit 2 itcm-fn1)
    (emit-blx 2)                     ; r0 = #x58D70011, dtcm-log[0x04] = #x58D70011
    ;; 6) Call NX ITCM Region 6 (#x00001000) -> triggers live PABT -> handler upgrades c5,c0,3 -> r0 = #x58D70031
    (emit-lit 2 itcm-nx-fn)
    (emit-blx 2)
    ;; 7) Read RO Region 5 (#x08002000 -> #x11223344), then write r0 -> triggers live DABT -> upgrades c5,c0,2!
    (emit-lit 5 ro-page)
    (emit-ldr 6 5 #x00)              ; r6 = #x11223344 (allowed under Priv RO AP=5)
    (setq dabt-store-pc *emit-pc*)
    (emit-str 0 5 #x00)              ; triggers DABT -> resumes & writes #x58D70031
    (emit-str 6 5 #x04)              ; writes pre-fault RO read sentinel #x11223344
    (emit-ldr 0 5 #x00)              ; read back #x58D70031 from upgraded page
    ;; 8) Forward verified result to ARM11 Core 0 via PXI9->11 + PXI_SYNC9 (wakes ARM11 via SPI #x50)
    (emit-lit 4 #x10008000)          ; PXI9 base
    (emit-lit 3 #x00008000)
    (emit-str 3 4 #x04)              ; PXI_CNT9 FIFO enable
    (emit-str 0 4 #x08)              ; PXI_SEND9 = #x58D70031
    (emit-lit 3 #x20005800)          ; bit 29 = pulse ARM11 GIC SPI #x50, sync byte = #x58
    (emit-str 3 4 #x00)              ; PXI_SYNC9
    ;; 9) Poll PXI_CNT9 bit 8 (RECV_EMPTY) for ARM11 ACK over PXI11->9
    (let ((wait-ack *emit-pc*))
      (declare (type u32 wait-ack))
      (emit-ldr 3 4 #x04)
      (emit-tst-imm12 3 #xC01)       ; #x100 = RECV_EMPTY
      (emit-bne wait-ack))
    (emit-ldr 7 4 #x0C)              ; r7 = PXI_RECV9 ACK (#x58D700A9)
    (emit-ldrb 8 4 #x00)             ; r8 = PXI_SYNC9 byte 0 (#xA9)
    (emit-str 7 1 #x1C)              ; dtcm-log[0x1C] = ARM11 ACK
    (emit-str 8 1 #x20)              ; dtcm-log[0x20] = PXI_SYNC9 byte 0
    (setq a9-park *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM11 Core 0 Program at #x1FF80100 (literal pool #x1FF80300) ----
    (setq *emit-arm9* 0 *emit-pc* #x1FF80100 *emit-lit* #x1FF80300)
    (emit-lit 4 #x10163000)          ; PXI11 base
    (emit-lit 10 #x17E00100)         ; GICC base
    (emit-lit 11 arm11-log)
    (emit-lit 0 #x00008000)
    (emit-str 0 4 #x04)              ; PXI_CNT11 FIFO enable
    (emit-lit 0 #x80000000)
    (emit-str 0 4 #x00)              ; PXI_SYNC11 IRQ_EN
    (emit-wfi)                       ; Wait for ARM9 PXI_SYNC9 -> GIC SPI #x50
    ;; Woke from WFI: ack GICC_IAR/EOIR, read sync byte & PXI_RECV11, verify, send ACK
    (emit-ldr 3 10 #x0C)             ; GICC_IAR -> #x50
    (emit-str 3 11 #x00)             ; arm11-log[0x00] = #x50
    (emit-str 3 10 #x10)             ; GICC_EOIR
    (emit-ldrb 2 4 #x00)             ; PXI_SYNC11 byte 0 -> #x58
    (emit-str 2 11 #x04)             ; arm11-log[0x04] = #x58
    (emit-ldr 0 4 #x0C)              ; PXI_RECV11 -> #x58D70031
    (emit-str 0 11 #x08)             ; arm11-log[0x08] = received ARM9 result
    (emit-lit 1 #x58D70031)
    (emit-cmp-reg 0 1)
    (let ((neq-patch *emit-pc*))
      (declare (type u32 neq-patch))
      (emit-w 0)                     ; placeholder for BNE bad_ack
      (emit-lit 2 #x58D700A9)        ; good ACK
      (let ((send-patch *emit-pc*))
        (declare (type u32 send-patch))
        (emit-w 0)                   ; placeholder for B send_ack
        (let ((bad-pc *emit-pc*))
          (declare (type u32 bad-pc))
          (let ((saved *emit-pc*))
            (declare (type u32 saved))
            (setq *emit-pc* neq-patch)
            (emit-bne bad-pc)
            (setq *emit-pc* saved))
          (emit-lit 2 #xBAD00000)
          (let ((send-pc *emit-pc*))
            (declare (type u32 send-pc))
            (let ((saved *emit-pc*))
              (declare (type u32 saved))
              (setq *emit-pc* send-patch)
              (emit-b send-pc)
              (setq *emit-pc* saved))
            (emit-lit 3 #x0000A900)  ; PXI_SYNC11 send byte = #xA9 (no IRQ pulse)
            (emit-str 3 4 #x00)
            (emit-str 2 4 #x08)      ; PXI_SEND11 = ACK
            (emit-str 2 11 #x0C)     ; arm11-log[0x0C] = sent ACK
            (setq a11-park *emit-pc*)
            (emit-park)))))

    ;; Reset ARM9 SCTLR/ITCM/DTCM to OFF so ARM9's own MCR sequence must enable them live
    (setf (aref (arm-cp15 *arm9*) +cp15-control+) #x00000078
          (aref (arm-cp15 *arm9*) +cp15-itcm+) 0
          (aref (arm-cp15 *arm9*) +cp15-dtcm+) 0
          (arm-vbase *arm9*) 0
          (arm-pc *arm9*) #x08000000
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 0
          (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xD3
          (arm-halted *arm11-0*) 0)
    (arm-set-mode-r13 *arm9* +mode-abt+ #xFFF03800)
    (setq *bus-master* 0)

    ;; Phase 1: after 12 lle-steps, ARM11 Core 0 is halted in WFI while ARM9 configures MPU/TCM
    (dotimes (i 12) (lle-step))
    (check-eq 1  (arm-halted *arm11-0*) 1)
    (check-eq 2  (arm-halted *arm9*) 0)

    ;; Phase 2: step until ARM9 recovers from PABT+DABT, wakes ARM11 over PXI, gets ACK, and both park
    (dotimes (i 250) (lle-step))

    ;; 1) Both CPUs parked cleanly; ARM9 ITCM/DTCM/MPU enabled and permissions upgraded
    (check-eq 3  (arm-pc *arm9*) a9-park)
    (check-eq 4  (arm-pc *arm11-0*) a11-park)
    (check-eq 5  (arm-halted *arm9*) 0)
    (check-eq 6  (arm-halted *arm11-0*) 0)
    (check-eq 7  (logand (aref (arm-cp15 *arm9*) +cp15-control+) #x00050001) #x00050001)
    (check-eq 8  (aref (arm-cp15 *arm9*) +cp15-itcm+) #x00000024)
    (check-eq 9  (aref (arm-cp15 *arm9*) +cp15-dtcm+) #xFFF0000A)
    (check-eq 10 (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 2)) #x03333330) ; Ext Data AP (upgraded r5=3)
    (check-eq 11 (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 0)) #x00003FFC) ; Std Data AP mirrored
    (check-eq 12 (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 3)) #x03000330) ; Ext Inst AP (upgraded r6=3)
    (check-eq 13 (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 1)) #x0000303C) ; Std Inst AP mirrored

    ;; 2) ITCM/DTCM execution + PABT + DABT recovery telemetry in DTCM & upgraded WRAM page
    (check-eq 14 (lle-phys-read32 1 (+ dtcm-log #x00)) #x58D70001)     ; initial DTCM write
    (check-eq 15 (lle-phys-read32 1 (+ dtcm-log #x04)) #x58D70011)     ; ITCM callee + DTCM stack result
    (check-eq 16 (lle-phys-read32 1 (+ dtcm-log #x08)) 1)              ; pabt_count == 1
    (check-eq 17 (lle-phys-read32 1 (+ dtcm-log #x0C)) itcm-nx-fn)     ; pabt_pc == #x00001000
    (check-eq 18 (lle-phys-read32 1 (+ dtcm-log #x10)) 1)              ; dabt_count == 1
    (check-eq 19 (lle-phys-read32 1 (+ dtcm-log #x14)) dabt-store-pc)  ; dabt_pc == faulting STR PC
    (check-eq 20 (lle-phys-read32 1 (+ dtcm-log #x18)) #x03533330)     ; pre-upgrade Ext Data AP
    (check-eq 21 (lle-phys-read32 1 (+ ro-page #x00))  #x58D70031)     ; retried store succeeded!
    (check-eq 22 (lle-phys-read32 1 (+ ro-page #x04))  #x11223344)     ; pre-fault RO read sentinel

    ;; 3) Coupled PXI9->11 (GIC SPI #x50 WFI wake) + PXI11->9 ACK telemetry
    (check-eq 23 (lle-phys-read32 0 (+ arm11-log #x00)) #x00000050)    ; GICC_IAR == SPI #x50
    (check-eq 24 (lle-phys-read32 0 (+ arm11-log #x04)) #x00000058)    ; PXI_SYNC11 byte 0 == #x58
    (check-eq 25 (lle-phys-read32 0 (+ arm11-log #x08)) #x58D70031)    ; ARM11 received verified result
    (check-eq 26 (lle-phys-read32 0 (+ arm11-log #x0C)) #x58D700A9)    ; ARM11 sent good ACK
    (check-eq 27 (lle-phys-read32 1 (+ dtcm-log #x1C))  #x58D700A9)    ; ARM9 received ARM11 ACK
    (check-eq 28 (lle-phys-read32 1 (+ dtcm-log #x20))  #x000000A9)    ; ARM9 saw PXI_SYNC9 byte 0 == #xA9

    ;; 4) Clean final state: zero faults, zero IRQ lines, GICC_IAR == 1023, zero unmapped accesses
    (check-eq 29 *lle-fault* 0)
    (check-eq 30 (arm-irq-line *arm11-0*) 0)
    (check-eq 31 (arm-irq-line *arm9*) 0)
    (setq *bus-master* 0)
    (check-eq 32 (lle-phys-read32 0 #x17E0010C) 1023)
    (check-eq 33 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-coupled-arm9-mpu-tcm-fault-pxi)
  (when (/= *fail* 0)
    (error "ctr_lle_coupled_arm9_mpu_tcm_fault_pxi failed"))
  (say 0 "ctr_lle_coupled_arm9_mpu_tcm_fault_pxi: PASS")
  nil)

(main)
