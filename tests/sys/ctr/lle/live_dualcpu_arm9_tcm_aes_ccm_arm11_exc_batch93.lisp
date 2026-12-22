;;;; live_dualcpu_arm9_tcm_aes_ccm_arm11_exc_batch93.lisp - 3DS (CTR) LLE Batch 93:
;;;;   Live Dual-CPU ARM11 MPCore + ARM946E-S Hardware Integration via lle-step:
;;;;   - Live ARM11 Core 0 (System mode #x1F):
;;;;     1) Enables High Vectors (CP15 SCTLR.V=1 -> #xFFFF0000) backed by Boot11 trampolines.
;;;;     2) Executes live SVC #0x93 -> High Vector #xFFFF0008 (SVC mode #x13), extracts SVC imm
;;;;        from [lr, #-4], increments r0 (#x5C930000 -> #x5C930001), returns via MOVS pc, lr.
;;;;     3) Executes live UDF #0 (#xE7F000F0) -> High Vector #xFFFF0004 (UND mode #x1B), verifies
;;;;        faulting opcode & mode, recovers cleanly via MOVS pc, lr.
;;;;     4) Calls Thumb-1 subroutine at #x1FF80701 via BLX (MOVS/LSLS/ADDS/BX lr) -> #x00004A93,
;;;;        returning cleanly to ARM mode.
;;;;     5) Enables VFPv2 (CPACR + FPEXC.EN) and runs live VMLA.F32: 2.0f + 3.0f * 4.5f = 15.5f (#x41780000).
;;;;     6) Sends PXI11->9 request (#x9300CAFE + FCRAM #x20009000), triggers PXI_SYNC11 -> ARM9 IRQ9 #12,
;;;;        halts in WFI, wakes on GIC SPI #x50, and performs live on-CPU verification of ARM9 crypto outputs.
;;;;   - Live ARM946E-S:
;;;;     1) Wakes from WFI on IRQ9 #12, pops PXI11->9 request token & FCRAM base.
;;;;     2) Configures CP15 MPU regions 0..3 (4 GiB bg, ITCM 32 KiB, DTCM 16 KiB, Boot9 64 KiB Priv-RO),
;;;;        extended Data/Inst AP (#x00005333), and enables MPU + HIVECS (SCTLR=#x00052079).
;;;;     3) Reads Boot9 sentinel (#xFFFF0040 -> #xB0079093) under MPU RO, verifies ITCM mirror
;;;;        (#x01FFA000 -> #x00002000) and DTCM (#xFFF00100) scratchpad R/W.
;;;;     4) Runs live hardware AES-128-CTR (#x10009000, NIST SP 800-38A F.5.1, 2 blocks) + IRQ9 #15 ack
;;;;        and verifies 128-bit counter increment (#xFCFE0001).
;;;;     5) Runs live hardware AES-128-CCM (#x10009000, mode 1 enc -> mode 0 dec, 1 AAD + 1 payload, 16B MAC)
;;;;        + IRQ9 #15 ack, verifying MAC_VALID (bit 21) and bit-for-bit plaintext recovery on-CPU.
;;;;     6) Runs live hardware SHA-1 (#x1000A000, mode 2, FIPS 180-4) over the 8 AES-128-CTR ciphertext
;;;;        words + IRQ9 #21 ack, writes all 5 SHA-1 digest words to shared FCRAM, and sends summary
;;;;        reply (ack #x9300ACE9, AES-CTR C1[0], SHA-1 H0) back to ARM11 via PXI9->11 + GIC SPI #x50.
;;;;   - Verifies live execution on both CPUs, zero unexpected faults (*lle-fault* == 0),
;;;;     clean IRQ/GIC state, and zero unmapped accesses (*lle-unmapped* == u0).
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
  (lle-write32 *emit-arm9* *emit-pc* word)
  (setq *emit-pc* (+ *emit-pc* 4))
  nil)

(defun emit-lit (rd val)
  (declare (type u32 rd val))
  (let ((off (- *emit-lit* (+ *emit-pc* 8))))
    (declare (type u32 off))
    (lle-write32 *emit-arm9* *emit-lit* val)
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

(defun emit-str (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5800000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldr (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5900000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-strb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5C00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-ldrb (rd rn off)
  (declare (type u32 rd rn off))
  (emit-w (logior #xE5D00000 (ash (logand rn #xF) 16) (ash (logand rd #xF) 12) (logand off #xFFF)))
  nil)

(defun emit-eor (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0200000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-orr (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE1800000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
  nil)

(defun emit-and (rd rn rm)
  (declare (type u32 rd rn rm))
  (emit-w (logior #xE0000000
                  (ash (logand rn #xF) 16)
                  (ash (logand rd #xF) 12)
                  (logand rm #xF)))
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

(defun emit-mrs-cpsr (rd)
  (declare (type u32 rd))
  (emit-w (logior #xE10F0000 (ash (logand rd #xF) 12)))
  nil)

(defun emit-blx-r (rm)
  (declare (type u32 rm))
  (emit-w (logior #xE12FFF30 (logand rm #xF)))
  nil)

(defun emit-svc (imm24)
  (declare (type u32 imm24))
  (emit-w (logior #xEF000000 (logand imm24 #xFFFFFF)))
  nil)

(defun emit-wfi ()
  (emit-w #xEE070F90)
  nil)

(defun emit-park ()
  (emit-w #xEAFFFFFE)
  nil)

(defun test-live-dualcpu-arm9-tcm-aes-ccm-arm11-exc-batch93 ()
  (lle-reset)
  (let ((u0 *lle-unmapped*)
        (insns11-0 *lle-insns*)
        (insns9-0 *lle-arm9-insns*)
        (fcram-buf #x20009000)
        (arm9-log #x08004000)
        (arm11-log #x1FF80600)
        (thumb-fn #x1FF80700)
        (und-hdlr #x1FF80800)
        (svc-hdlr #x1FF80900)
        (arm9-park-pc 0)
        (arm11-park-pc 0))
    (declare (type u64 u0 insns11-0 insns9-0)
             (type u32 fcram-buf arm9-log arm11-log thumb-fn und-hdlr svc-hdlr arm9-park-pc arm11-park-pc))

    ;; Enable MPCore GIC SPI #x50 (PXI_SYNC9) on ARM11 Core 0
    (gic-enable-core-id #x50 0)

    ;; Configure ARM9 IRQ9 controller: clear IF, enable #12 (PXI_SYNC11), #15 (AES), #21 (SHA)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (logior (ash 1 12) (ash 1 15) (ash 1 21)))

    ;; Enable ARM9 PXI FIFO and PXI_SYNC9 IRQ_EN so ARM11's PXI_SYNC11 wakes ARM9 from WFI
    (lle-write32 1 #x10008004 #x00008000)
    (lle-write32 1 #x10008000 #x80000000)

    ;; Zero shared FCRAM buffer and CPU result logs
    (dotimes (i 24)
      (lle-write32 0 (+ fcram-buf (* i 4)) 0)
      (lle-write32 1 (+ arm9-log (* i 4)) 0)
      (lle-write32 0 (+ arm11-log (* i 4)) 0))

    ;; Seed ARM11 Boot11 High Vector trampolines (#xFFFF0004 UND -> und-hdlr, #xFFFF0008 SVC -> svc-hdlr)
    (mem-write 32 (+ +boot11+ #x04) #xE59FF014 :le) ; LDR pc, [pc, #0x14] -> [#xFFFF0020]
    (mem-write 32 (+ +boot11+ #x08) #xE59FF014 :le) ; LDR pc, [pc, #0x14] -> [#xFFFF0024]
    (mem-write 32 (+ +boot11+ #x20) und-hdlr   :le)
    (mem-write 32 (+ +boot11+ #x24) svc-hdlr   :le)

    ;; Seed ARM9 Boot9 sentinel at #xFFFF0040 (read through MPU Region 3 Privileged RO)
    (mem-write 32 (+ +boot9+ #x40) #xB0079093 :le)

    ;; Assemble ARM11 Thumb-1 interworking subroutine at #x1FF80700:
    ;;   MOVS r0, #0x4A (#x204A)
    ;;   LSLS r0, r0, #8 (#x0200) -> #x4A00
    ;;   ADDS r0, #0x93 (#x3093) -> #x4A93
    ;;   BX   lr        (#x4770) -> return to ARM mode
    (lle-write32 0 (+ thumb-fn #x00) #x0200204A)
    (lle-write32 0 (+ thumb-fn #x04) #x47703093)

    ;; ---- Assemble ARM11 High Vector UND handler at #x1FF80800 ----
    (setq *emit-arm9* 0
          *emit-pc* und-hdlr
          *emit-lit* (+ und-hdlr #x80))
    (emit-w #xE51E1004)             ; LDR r1, [lr, #-4] -> faulting UDF opcode (#xE7F000F0)
    (emit-mrs-cpsr 2)               ; MRS r2, CPSR
    (emit-and-imm 2 2 #x1F)         ; mode = #x1B (UND)
    (emit-str 1 11 #x00C)           ; arm11-log[3] = #xE7F000F0
    (emit-str 2 11 #x010)           ; arm11-log[4] = #x0000001B
    (emit-w #xE1B0F00E)             ; MOVS pc, lr (clean exception return to System mode)

    ;; ---- Assemble ARM11 High Vector SVC handler at #x1FF80900 ----
    (setq *emit-arm9* 0
          *emit-pc* svc-hdlr
          *emit-lit* (+ svc-hdlr #x80))
    (emit-w #xE51E1004)             ; LDR r1, [lr, #-4] -> SVC #0x93 (#xEF000093)
    (emit-and-imm 1 1 #xFF)         ; extract imm = #x93
    (emit-mrs-cpsr 2)               ; MRS r2, CPSR
    (emit-and-imm 2 2 #x1F)         ; mode = #x13 (SVC)
    (emit-str 1 11 #x000)           ; arm11-log[0] = #x00000093
    (emit-str 2 11 #x004)           ; arm11-log[1] = #x00000013
    (emit-add-imm 0 0 1)            ; r0 = r0 + 1 (#x5C930000 -> #x5C930001)
    (emit-w #xE1B0F00E)             ; MOVS pc, lr (clean exception return to System mode)

    ;; ---- Assemble live ARM11 Core 0 main program at #x1FF80100 (literal pool #x1FF80400) ----
    (setq *emit-arm9* 0
          *emit-pc* #x1FF80100
          *emit-lit* #x1FF80400)

    ;; r10 = GICC (#x17E00100), r11 = arm11-log (#x1FF80600)
    (emit-lit 10 #x17E00100)
    (emit-lit 11 arm11-log)

    ;; 1) Enable ARM11 High Vectors (CP15 SCTLR.V = bit 13 -> #xFFFF0000)
    (emit-mrc-p15 0 1 0 0)
    (emit-lit 1 #x00002000)
    (emit-orr 0 0 1)
    (emit-mcr-p15 0 1 0 0)

    ;; 2) Live High Vector SVC #0x93 round-trip (System -> SVC -> System)
    (emit-lit 0 #x5C930000)
    (emit-svc #x93)
    (emit-str 0 11 #x008)           ; arm11-log[2] = #x5C930001

    ;; 3) Live High Vector UND (#xE7F000F0 = UDF #0) round-trip (System -> UND -> System)
    (emit-w #xE7F000F0)

    ;; 4) Live ARM <-> Thumb-1 interworking via BLX Rm -> BX lr
    (emit-lit 1 (+ thumb-fn 1))
    (emit-blx-r 1)
    (emit-str 0 11 #x014)           ; arm11-log[5] = #x00004A93

    ;; 5) Live VFPv2 FP32 check: 2.0f + 3.0f * 4.5f = 15.5f (#x41780000)
    (emit-lit 0 #x00F00000)
    (emit-mcr-p15 0 1 0 2)          ; CPACR CP10/CP11 full access
    (emit-lit 0 #x40000000)
    (emit-vmsr-fpexc 0)             ; FPEXC.EN = 1
    (emit-vmov-s-from-r 0 0)        ; s0 = 2.0f (#x40000000)
    (emit-lit 1 #x40400000)
    (emit-vmov-s-from-r 1 1)        ; s1 = 3.0f
    (emit-lit 2 #x40900000)
    (emit-vmov-s-from-r 2 2)        ; s2 = 4.5f
    (emit-vmla-f32 0 1 2)           ; s0 = 2.0f + 3.0f * 4.5f = 15.5f (#x41780000)
    (emit-vmov-r-from-s 1 0)
    (emit-str 1 11 #x018)           ; arm11-log[6] = #x41780000

    ;; Record post-exception/interworking CPSR mode & T bit (must be System mode #x1F, T=0)
    (emit-mrs-cpsr 2)
    (emit-and-imm 2 2 #x3F)
    (emit-str 2 11 #x01C)           ; arm11-log[7] = #x0000001F

    ;; 6) Bidirectional PXI ARM11 -> ARM9 kick + WFI
    (emit-lit 0 #x10163000)         ; PXI11 base
    (emit-lit 1 #x00008000)
    (emit-str 1 0 #x004)            ; PXI_CNT11 FIFO enable
    (emit-lit 1 #x80000000)
    (emit-str 1 0 #x000)            ; PXI_SYNC11 IRQ_EN
    (emit-lit 1 #x9300CAFE)
    (emit-str 1 0 #x008)            ; PXI_SEND11 word 0 = request token
    (emit-lit 1 fcram-buf)
    (emit-str 1 0 #x008)            ; PXI_SEND11 word 1 = shared FCRAM base
    (emit-mov 1 #x93)
    (emit-strb 1 0 #x001)           ; PXI_SYNC11 byte 1 = sync byte #x93
    (emit-mov 1 #xA0)
    (emit-strb 1 0 #x003)           ; PXI_SYNC11 byte 3 = IRQ_EN | trigger -> ARM9 IRQ9 #12
    (emit-wfi)                      ; halt in WFI until ARM9 replies via PXI_SYNC9 -> GIC SPI #x50

    ;; 7) Woke on MPCore GIC SPI #x50: ack IAR/EOIR, pop ARM9 PXI reply, verify shared FCRAM outputs on-CPU
    (emit-ldr 3 10 #x00C)           ; GICC_IAR -> #x50
    (emit-str 3 11 #x020)           ; arm11-log[8] = #x00000050
    (emit-str 3 10 #x010)           ; GICC_EOIR
    (emit-ldrb 2 0 #x000)           ; PXI_SYNC11 byte 0 -> #x93
    (emit-str 2 11 #x024)           ; arm11-log[9] = #x00000093
    (emit-ldr 4 0 #x00C)            ; PXI_RECV11 word 0 = ack token (#x9300ACE9)
    (emit-str 4 11 #x028)           ; arm11-log[10]
    (emit-ldr 5 0 #x00C)            ; PXI_RECV11 word 1 = AES-128-CTR C1[0] (#x874D6191)
    (emit-str 5 11 #x02C)           ; arm11-log[11]
    (emit-ldr 6 0 #x00C)            ; PXI_RECV11 word 2 = SHA-1 H0 (#x46A1ED08)
    (emit-str 6 11 #x030)           ; arm11-log[12]

    ;; Live on-CPU verification against shared FCRAM (#x20009000) & expected NIST/FIPS constants
    (emit-lit 7 fcram-buf)
    (emit-ldr 1 7 #x000)            ; FCRAM AES-128-CTR C1[0]
    (emit-eor 8 1 5)                ; must match PXI C1[0]
    (emit-lit 2 #x874D6191)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x010)            ; FCRAM AES-128-CTR C2[0]
    (emit-lit 2 #x9806F66B)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x040)            ; FCRAM SHA-1 H0
    (emit-eor 2 1 6)                ; must match PXI SHA-1 H0
    (emit-orr 8 8 2)
    (emit-lit 2 #x46A1ED08)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-ldr 1 7 #x050)            ; FCRAM SHA-1 H4
    (emit-lit 2 #xFE0FCDF1)
    (emit-eor 1 1 2)
    (emit-orr 8 8 1)
    (emit-lit 2 #x9300ACE9)         ; expected ack token
    (emit-eor 1 4 2)
    (emit-orr 8 8 1)
    (emit-str 8 11 #x034)           ; arm11-log[13] = 0 on bit-for-bit match

    (setq arm11-park-pc *emit-pc*)
    (emit-park)

    ;; ---- Assemble live ARM946E-S program at #x00000100 (literal pool #x00000600) ----
    (setq *emit-arm9* 1
          *emit-pc* #x00000100
          *emit-lit* #x00000600)

    ;; r0 = PXI9 (#x10008000), r10 = IRQ9 (#x10001000), r11 = arm9-log (#x08004000)
    (emit-lit 0 #x10008000)
    (emit-lit 10 #x10001000)
    (emit-lit 11 arm9-log)

    ;; 1) Woke from WFI on IRQ9 #12: ack IRQ9_IF, read PXI_SYNC9 byte 0, pop request token & FCRAM base
    (emit-ldr 3 10 #x004)           ; IRQ9_IF -> #x00001000 (bit 12)
    (emit-str 3 11 #x000)           ; arm9-log[0]
    (emit-str 3 10 #x004)           ; W1C ack
    (emit-ldrb 2 0 #x000)           ; PXI_SYNC9 byte 0 -> #x93
    (emit-str 2 11 #x004)           ; arm9-log[1]
    (emit-ldr 4 0 #x00C)            ; PXI_RECV9 word 0 = #x9300CAFE
    (emit-str 4 11 #x008)           ; arm9-log[2]
    (emit-ldr 9 0 #x00C)            ; PXI_RECV9 word 1 = shared FCRAM base (#x20009000)
    (emit-str 9 11 #x00C)           ; arm9-log[3]

    ;; 2) Configure ARM946E-S CP15 MPU (Regions 0..3 + Extended Data/Inst AP) + Enable MPU & HIVECS
    (emit-lit 1 #x0000003F)         ; Region 0: 4 GiB background (sz=31, en=1)
    (emit-mcr-p15 1 6 0 0)
    (emit-lit 1 #x0000001D)         ; Region 1: ITCM #x00000000, 32 KiB (sz=14, en=1)
    (emit-mcr-p15 1 6 1 0)
    (emit-lit 1 #xFFF0001B)         ; Region 2: DTCM #xFFF00000, 16 KiB (sz=13, en=1)
    (emit-mcr-p15 1 6 2 0)
    (emit-lit 1 #xFFFF001F)         ; Region 3: Boot9 #xFFFF0000, 64 KiB (sz=15, en=1)
    (emit-mcr-p15 1 6 3 0)
    (emit-lit 1 #x00005333)         ; AP: R0=RW(3), R1=RW(3), R2=RW(3), R3=PrivRO(5)
    (emit-mcr-p15 1 5 0 2)          ; Extended Data AP (c5, c0, 2)
    (emit-mcr-p15 1 5 0 3)          ; Extended Inst AP (c5, c0, 3)
    (emit-lit 1 #x00052079)         ; ITCM en | DTCM en | HIVECS | MPU en
    (emit-mcr-p15 1 1 0 0)          ; CP15 c1, c0, 0
    (emit-mrc-p15 1 1 0 0)
    (emit-str 1 11 #x010)           ; arm9-log[4] = #x00052079

    ;; 3) Verify Boot9 read through MPU Region 3 RO + ITCM mirror (#x01FFA000 <-> #x00002000) + DTCM (#xFFF00100)
    (emit-lit 1 #xFFFF0040)
    (emit-ldr 2 1 #x000)            ; Boot9 sentinel = #xB0079093
    (emit-str 2 11 #x014)           ; arm9-log[5]
    (emit-lit 1 #x01FFA000)         ; ITCM mirror offset #x2000
    (emit-lit 2 #x9317C0DE)
    (emit-str 2 1 #x000)
    (emit-lit 1 #x00002000)         ; ITCM base offset #x2000
    (emit-ldr 2 1 #x000)            ; must read back #x9317C0DE
    (emit-str 2 11 #x018)           ; arm9-log[6]
    (emit-lit 1 #xFFF00100)         ; DTCM scratchpad
    (emit-lit 2 #x93D7C0DE)
    (emit-str 2 1 #x000)
    (emit-ldr 2 1 #x000)            ; must read back #x93D7C0DE
    (emit-str 2 11 #x01C)           ; arm9-log[7]

    ;; 4) Live ARM9 Hardware AES-128-CTR (#x10009000, NIST SP 800-38A F.5.1, 2 blocks)
    (emit-lit 4 #x10009000)         ; AES base
    (emit-mov 2 #x91)               ; AES_KEYCNT = slot #x11 | FIFO flush
    (emit-strb 2 4 #x011)
    (emit-lit 2 #x2B7E1516) (emit-str 2 4 #x100) ; KEY[0]
    (emit-lit 2 #x28AED2A6) (emit-str 2 4 #x100) ; KEY[1]
    (emit-lit 2 #xABF71588) (emit-str 2 4 #x100) ; KEY[2]
    (emit-lit 2 #x09CF4F3C) (emit-str 2 4 #x100) ; KEY[3]
    (emit-mov 2 #x11)
    (emit-strb 2 4 #x010)           ; AES_KEYSEL = slot #x11
    (emit-lit 2 #xF0F1F2F3) (emit-str 2 4 #x020) ; CTR[0]
    (emit-lit 2 #xF4F5F6F7) (emit-str 2 4 #x024) ; CTR[1]
    (emit-lit 2 #xF8F9FAFB) (emit-str 2 4 #x028) ; CTR[2]
    (emit-lit 2 #xFCFDFEFF) (emit-str 2 4 #x02C) ; CTR[3]
    (emit-lit 2 #x00020000)
    (emit-str 2 4 #x004)            ; AES_BLKCNT = 2 blocks
    (emit-lit 2 #xD0C00C00)         ; START | IRQ_EN | MODE=2 (CTR) | IN_BE | OUT_BE | FLUSH_R | FLUSH_W
    (emit-str 2 4 #x000)
    ;; Plaintext block 1
    (emit-lit 2 #x6BC1BEE2) (emit-str 2 4 #x008)
    (emit-lit 2 #x2E409F96) (emit-str 2 4 #x008)
    (emit-lit 2 #xE93D7E11) (emit-str 2 4 #x008)
    (emit-lit 2 #x7393172A) (emit-str 2 4 #x008)
    ;; Plaintext block 2
    (emit-lit 2 #xAE2D8A57) (emit-str 2 4 #x008)
    (emit-lit 2 #x1E03AC9C) (emit-str 2 4 #x008)
    (emit-lit 2 #x9EB76FAC) (emit-str 2 4 #x008)
    (emit-lit 2 #x45AF8E51) (emit-str 2 4 #x008)
    ;; Observe & ack AES IRQ9 #15 (#x00008000) and record updated CTR[3] (#xFCFE0001)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x020)           ; arm9-log[8] = #x00008000
    (emit-str 3 10 #x004)           ; W1C ack
    (emit-ldr 2 4 #x02C)
    (emit-str 2 11 #x024)           ; arm9-log[9] = #xFCFE0001

    ;; 5) Stream all 8 AES-128-CTR ciphertext words to shared FCRAM (#x20009000..#x2000901C) & live SHA-1 (#x1000A000)
    (emit-lit 5 #x1000A000)         ; ARM9 SHA1 base
    (emit-mov 1 #x2D)               ; INIT | IRQ_EN | OUT_BE | MODE=2 (SHA-1)
    (emit-str 1 5 #x000)
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)          ; pop AES_RDFIFO
      (when (= i 0)
        (emit-orr 6 2 2))           ; r6 = AES-CTR C1[0] for PXI reply
      (emit-str 2 9 (* i 4))        ; store CTR ciphertext word i to FCRAM
      (emit-str 2 5 #x080))         ; feed CTR ciphertext word i to SHA_INFIFO
    (emit-mov 1 #x2E)               ; FINAL | IRQ_EN | OUT_BE | MODE=2 (SHA-1) -> IRQ9 #21
    (emit-str 1 5 #x000)
    (emit-ldr 3 10 #x004)
    (emit-str 3 11 #x030)           ; arm9-log[12] = #x00200000
    (emit-str 3 10 #x004)           ; W1C ack
    ;; Store all 5 SHA-1 digest words (#x1000A040..#x1000A050) to FCRAM (#x20009040..#x20009050)
    (dotimes (i 5)
      (emit-ldr 2 5 (+ #x040 (* i 4)))
      (when (= i 0)
        (emit-orr 7 2 2))           ; r7 = SHA-1 H0 for PXI reply
      (emit-str 2 9 (+ #x040 (* i 4))))

    ;; 6) Live ARM9 Hardware AES-128-CCM Encrypt + Decrypt + MAC_VALID Verify (1 AAD + 1 payload, 16B MAC)
    (emit-lit 2 #x11223344) (emit-str 2 4 #x020) ; Nonce[0]
    (emit-lit 2 #x55667788) (emit-str 2 4 #x024) ; Nonce[1]
    (emit-lit 2 #x99AABBCC) (emit-str 2 4 #x028) ; Nonce[2]
    (emit-mov 2 0)          (emit-str 2 4 #x02C) ; Nonce[3]
    (emit-lit 2 #x00010001)
    (emit-str 2 4 #x004)            ; 1 payload block, 1 AAD block
    (emit-lit 2 #xC8070C00)         ; START | IRQ_EN | MODE=1 (CCM enc) | MAC_SIZE=7 (16B) | FLUSH
    (emit-str 2 4 #x000)
    ;; AAD block
    (emit-lit 2 #xA1A2A3A4) (emit-str 2 4 #x008)
    (emit-lit 2 #xB1B2B3B4) (emit-str 2 4 #x008)
    (emit-lit 2 #xC1C2C3C4) (emit-str 2 4 #x008)
    (emit-lit 2 #xD1D2D3D4) (emit-str 2 4 #x008)
    ;; Payload block
    (emit-lit 2 #x10203040) (emit-str 2 4 #x008)
    (emit-lit 2 #x50607080) (emit-str 2 4 #x008)
    (emit-lit 2 #x90A0B0C0) (emit-str 2 4 #x008)
    (emit-lit 2 #xD0E0F093) (emit-str 2 4 #x008)
    ;; Ack CCM encrypt IRQ9 #15
    (emit-ldr 3 10 #x004)
    (emit-str 3 10 #x004)
    ;; Pop 4 CCM ciphertext words -> FCRAM +0x20..+0x2C, and 4 MAC tag words -> FCRAM +0x30..+0x3C
    (dotimes (i 8)
      (emit-ldr 2 4 #x00C)
      (emit-str 2 9 (+ #x020 (* i 4))))

    ;; CCM Decrypt & MAC Verify (MAC_INPUT_SRC=0)
    (emit-lit 2 #x11223344) (emit-str 2 4 #x020)
    (emit-lit 2 #x55667788) (emit-str 2 4 #x024)
    (emit-lit 2 #x99AABBCC) (emit-str 2 4 #x028)
    (emit-mov 2 0)          (emit-str 2 4 #x02C)
    (dotimes (i 4)
      (emit-ldr 2 9 (+ #x030 (* i 4)))
      (emit-str 2 4 (+ #x030 (* i 4)))) ; AES_MAC[0..3]
    (emit-lit 2 #x00010001)
    (emit-str 2 4 #x004)
    (emit-lit 2 #xC0070C00)         ; START | IRQ_EN | MODE=0 (CCM dec) | MAC_SIZE=7 (16B) | FLUSH
    (emit-str 2 4 #x000)
    ;; Feed same AAD block
    (emit-lit 2 #xA1A2A3A4) (emit-str 2 4 #x008)
    (emit-lit 2 #xB1B2B3B4) (emit-str 2 4 #x008)
    (emit-lit 2 #xC1C2C3C4) (emit-str 2 4 #x008)
    (emit-lit 2 #xD1D2D3D4) (emit-str 2 4 #x008)
    ;; Feed 4 ciphertext words from FCRAM +0x20..+0x2C
    (dotimes (i 4)
      (emit-ldr 2 9 (+ #x020 (* i 4)))
      (emit-str 2 4 #x008))
    ;; Ack CCM decrypt IRQ9 #15
    (emit-ldr 3 10 #x004)
    (emit-str 3 10 #x004)
    ;; Record AES_CNT bit 21 (MAC_VALID = #x00200000)
    (emit-ldr 2 4 #x000)
    (emit-lit 3 #x00200000)
    (emit-and 2 2 3)
    (emit-str 2 11 #x028)           ; arm9-log[10] = #x00200000
    ;; Verify all 4 decrypted payload words match original plaintext on-CPU
    (emit-mov 8 0)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x10203040) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x50607080) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #x90A0B0C0) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-ldr 2 4 #x00C) (emit-lit 3 #xD0E0F093) (emit-eor 2 2 3) (emit-orr 8 8 2)
    (emit-str 8 11 #x02C)           ; arm9-log[11] = 0 on bit-for-bit CCM round-trip match

    ;; 7) Send reply token + AES-CTR C1[0] + SHA-1 H0 over PXI9->11 and trigger PXI_SYNC9 -> GIC SPI #x50
    (emit-lit 1 #x9300ACE9)
    (emit-str 1 0 #x008)            ; PXI_SEND9 word 0 = ack token
    (emit-str 6 0 #x008)            ; PXI_SEND9 word 1 = AES-128-CTR C1[0]
    (emit-str 7 0 #x008)            ; PXI_SEND9 word 2 = SHA-1 H0
    (emit-lit 1 #xA0009300)         ; IRQ_EN | pulse ARM11 GIC SPI #x50 | sync byte #x93
    (emit-str 1 0 #x000)            ; PXI_SYNC9 -> wakes WFI-halted ARM11 Core 0

    (setq arm9-park-pc *emit-pc*)
    (emit-park)

    ;; Launch ARM11 Core 0 in System mode (#xDF: Sys, IRQ/FIQ masked, A32) and ARM946E-S halted in WFI
    (setf (arm-pc *arm11-0*) #x1FF80100
          (arm-cpsr *arm11-0*) #xDF
          (arm-halted *arm11-0*) 0
          (arm-pc *arm9*) #x00000100
          (arm-cpsr *arm9*) #xD3
          (arm-halted *arm9*) 1)

    ;; Step live dual-CPU loop until full ARM11 exc/Thumb/VFP + ARM9 MPU/TCM/AES-CTR/AES-CCM/SHA-1/PXI completes
    (dotimes (i 900) (lle-step))

    ;; Verify both CPUs executed live instructions and reached their park loops cleanly
    (check-eq 1  (if (> *lle-insns* insns11-0) 1 0) 1)
    (check-eq 2  (if (> *lle-arm9-insns* insns9-0) 1 0) 1)
    (check-eq 3  (arm-pc *arm11-0*) arm11-park-pc)
    (check-eq 4  (arm-pc *arm9*) arm9-park-pc)
    (check-eq 5  (arm-halted *arm11-0*) 0)
    (check-eq 6  (arm-halted *arm9*) 0)
    (check-eq 7  (arm-irq-line *arm11-0*) 0)
    (check-eq 8  (arm-irq-line *arm9*) 0)
    (check-eq 9  (lle-read32 1 #x10001004) 0)
    (check-eq 10 (lle-read32 0 #x17E0010C) 1023)

    ;; Verify ARM11 Core 0 log (High Vector SVC/UND, Thumb-1 BLX/BX, VFPv2, PXI reply, live on-CPU diff == 0)
    (check-eq 11 (lle-read32 0 (+ arm11-log #x00)) #x00000093)
    (check-eq 12 (lle-read32 0 (+ arm11-log #x04)) #x00000013)
    (check-eq 13 (lle-read32 0 (+ arm11-log #x08)) #x5C930001)
    (check-eq 14 (lle-read32 0 (+ arm11-log #x0C)) #xE7F000F0)
    (check-eq 15 (lle-read32 0 (+ arm11-log #x10)) #x0000001B)
    (check-eq 16 (lle-read32 0 (+ arm11-log #x14)) #x00004A93)
    (check-eq 17 (lle-read32 0 (+ arm11-log #x18)) #x41780000)
    (check-eq 18 (lle-read32 0 (+ arm11-log #x1C)) #x0000001F)
    (check-eq 19 (lle-read32 0 (+ arm11-log #x20)) #x00000050)
    (check-eq 20 (lle-read32 0 (+ arm11-log #x24)) #x00000093)
    (check-eq 21 (lle-read32 0 (+ arm11-log #x28)) #x9300ACE9)
    (check-eq 22 (lle-read32 0 (+ arm11-log #x2C)) #x874D6191)
    (check-eq 23 (lle-read32 0 (+ arm11-log #x30)) #x46A1ED08)
    (check-eq 24 (lle-read32 0 (+ arm11-log #x34)) #x00000000)

    ;; Verify ARM946E-S log (PXI wake, CP15 MPU+HIVECS, Boot9 RO, ITCM/DTCM, AES-CTR, AES-CCM, SHA-1)
    (check-eq 25 (lle-read32 1 (+ arm9-log #x00)) #x00001000)
    (check-eq 26 (lle-read32 1 (+ arm9-log #x04)) #x00000093)
    (check-eq 27 (lle-read32 1 (+ arm9-log #x08)) #x9300CAFE)
    (check-eq 28 (lle-read32 1 (+ arm9-log #x0C)) fcram-buf)
    (check-eq 29 (lle-read32 1 (+ arm9-log #x10)) #x00052079)
    (check-eq 30 (lle-read32 1 (+ arm9-log #x14)) #xB0079093)
    (check-eq 31 (lle-read32 1 (+ arm9-log #x18)) #x9317C0DE)
    (check-eq 32 (lle-read32 1 (+ arm9-log #x1C)) #x93D7C0DE)
    (check-eq 33 (lle-read32 1 (+ arm9-log #x20)) #x00008000)
    (check-eq 34 (lle-read32 1 (+ arm9-log #x24)) #xFCFDFF01)
    (check-eq 35 (lle-read32 1 (+ arm9-log #x28)) #x00200000)
    (check-eq 36 (lle-read32 1 (+ arm9-log #x2C)) #x00000000)
    (check-eq 37 (lle-read32 1 (+ arm9-log #x30)) #x00200000)

    ;; Verify all 8 AES-128-CTR ciphertext words in shared FCRAM (NIST SP 800-38A F.5.1)
    (check-eq 38 (lle-read32 0 (+ fcram-buf #x00)) #x874D6191)
    (check-eq 39 (lle-read32 0 (+ fcram-buf #x04)) #xB620E326)
    (check-eq 40 (lle-read32 0 (+ fcram-buf #x08)) #x1BEF6864)
    (check-eq 41 (lle-read32 0 (+ fcram-buf #x0C)) #x990DB6CE)
    (check-eq 42 (lle-read32 0 (+ fcram-buf #x10)) #x9806F66B)
    (check-eq 43 (lle-read32 0 (+ fcram-buf #x14)) #x7970FDFF)
    (check-eq 44 (lle-read32 0 (+ fcram-buf #x18)) #x8617187B)
    (check-eq 45 (lle-read32 0 (+ fcram-buf #x1C)) #xB9FFFDFF)

    ;; Verify all 5 FIPS 180-4 SHA-1 digest words in shared FCRAM
    (check-eq 46 (lle-read32 0 (+ fcram-buf #x40)) #x46A1ED08)
    (check-eq 47 (lle-read32 0 (+ fcram-buf #x44)) #x311C487F)
    (check-eq 48 (lle-read32 0 (+ fcram-buf #x48)) #x6E1F826A)
    (check-eq 49 (lle-read32 0 (+ fcram-buf #x4C)) #xD4DF3316)
    (check-eq 50 (lle-read32 0 (+ fcram-buf #x50)) #xFE0FCDF1)

    ;; Zero unexpected faults and zero unmapped bus accesses
    (check-eq 51 *lle-fault* 0)
    (check-eq 52 (if (= *lle-unmapped* u0) 1 0) 1))
  nil)

(defun main ()
  (test-live-dualcpu-arm9-tcm-aes-ccm-arm11-exc-batch93)
  (if (= *fail* 0)
      (progn
        (say 0 "ctr_lle_live_dualcpu_arm9_tcm_aes_ccm_arm11_exc_batch93: PASS")
        0)
      (progn
        (say 0 "ctr_lle_live_dualcpu_arm9_tcm_aes_ccm_arm11_exc_batch93: FAIL (" (udec *fail*) " failures)")
        1)))

(main)
