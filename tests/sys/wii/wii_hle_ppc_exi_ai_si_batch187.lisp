;;;; wii_hle_ppc_exi_ai_si_batch187.lisp - Wii/GC HLE/MLE Batch 187:
;;;;   Live Broadway PPC32 guest execution driving:
;;;;     1) Dual EXI Memory Cards Slot A (0xCC006800) and Slot B (0xCC006814):
;;;;        independent ID read, sector 0 erase (0xF1), 4-byte program (0xF2,
;;;;        #xAAAA1870 on Slot A and #xBBBB1871 on Slot B), and readback (0x52)
;;;;        without cross-talk; plus EXI2 AD16 (0xCC006828) ID (#x04120000) and
;;;;        scratchpad (#xAD161872) write/readback.
;;;;     2) SI channel 0 rumble + poll: write SIC0OUTBUF (0xCC006400) with
;;;;        rumble bit on (#x00400301), configure SIPOLL (0xCC006430), trigger
;;;;        SICOMCSR (0xCC006434) poll command, verify *si-rumble* and channel 0
;;;;        button/stick state.
;;;;     3) AI 32/48 kHz sample counter (0xCD006C00) + DSP init mailbox
;;;;        (0xCC005004/0xCC005006) returning #x80544348 after DSP_CSR init.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-sth (rs d ra)
  (logior (ash 44 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

;; Helper: emit EXI immediate write using channel base register BASE-REG
(defun emit-exi-wr (base-reg val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 base-reg)) ; EXIx_DATA
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C base-reg))) ; EXIx_CR

;; Helper: emit EXI immediate 4-byte read into r4 using BASE-REG
(defun emit-exi-rd4 (base-reg)
  (emit (ppc-li 4 #x31))           ; TSTART=1, DMA=0, RW=0 (read), TLEN=3 (4 bytes)
  (emit (ppc-stw 4 #x0C base-reg)) ; EXIx_CR
  (emit (ppc-lwz 4 #x10 base-reg))) ; EXIx_DATA

;; Helper: emit EXI select (CS bit 7) / deselect (W1C TCINT)
(defun emit-exi-sel (base-reg)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 base-reg)))
(defun emit-exi-desel (base-reg)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 base-reg)))

;; Helper: emit full Memory Card ID / erase / program / readback on BASE-REG
(defun emit-exi-card-test (base-reg payload id-off rd-off)
  ;; Read Card ID (0x00 -> 0x00000004)
  (emit-exi-sel base-reg)
  (emit-exi-wr base-reg #x00000000 #x15)
  (emit-exi-rd4 base-reg)
  (emit (ppc-stw 4 id-off 14))
  (emit-exi-desel base-reg)
  ;; Erase sector 0 (0xF1 0x00 0x00)
  (emit-exi-sel base-reg)
  (emit-exi-wr base-reg #xF1000000 #x25)
  (emit-exi-desel base-reg)
  ;; Program 4 bytes to sector 0 (0xF2 + 4-byte addr + 4-byte payload)
  (emit-exi-sel base-reg)
  (emit-exi-wr base-reg #xF2000000 #x05)
  (emit-exi-wr base-reg #x00000000 #x35)
  (emit-exi-wr base-reg payload #x35)
  (emit-exi-desel base-reg)
  ;; Read back 4 bytes from sector 0 (0x52 + 4-byte addr + read 4 bytes)
  (emit-exi-sel base-reg)
  (emit-exi-wr base-reg #x52000000 #x05)
  (emit-exi-wr base-reg #x00000000 #x35)
  (emit-exi-rd4 base-reg)
  (emit (ppc-stw 4 rd-off 14))
  (emit-exi-desel base-reg))

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80004000)
(dol-boot)
(ref-hid-reset)
(exi-card-attach 0)
(exi-card-attach 1)

;; Zero result buffer (0x5000..0x50FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Assemble live Broadway PPC32 guest program at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 14 #x80005000)          ; r14 = result buffer VA 0x80005000
(emit-li32 18 #xCC006800)          ; r18 = EXI0 (Slot A) regs VA 0xCC006800
(emit-li32 22 #xCC006814)          ; r22 = EXI1 (Slot B) regs VA 0xCC006814
(emit-li32 23 #xCC006828)          ; r23 = EXI2 (AD16) regs VA 0xCC006828
(emit-li32 19 #xCC006400)          ; r19 = SI regs VA 0xCC006400
(emit-li32 20 #xCD006C00)          ; r20 = Hollywood AI regs VA 0xCD006C00
(emit-li32 21 #xCC005000)          ; r21 = DSP regs VA 0xCC005000

;; ============================================================================
;; Part 1: Dual EXI Memory Cards (Slot A & Slot B) + EXI2 AD16 Scratchpad
;; ============================================================================
(emit-exi-card-test 18 #xAAAA1870 #x00 #x04)
(emit-exi-card-test 22 #xBBBB1871 #x08 #x0C)

;; EXI2 AD16 ID (0x00000000 -> 0x04120000)
(emit-exi-sel 23)
(emit-exi-wr 23 #x00000000 #x35)
(emit-exi-rd4 23)
(emit (ppc-stw 4 #x10 14))
(emit-exi-desel 23)

;; EXI2 AD16 scratchpad write (#xA0 -> #xAD161872)
(emit-exi-sel 23)
(emit-exi-wr 23 #xA0000000 #x35)
(emit-exi-wr 23 #xAD161872 #x35)
(emit-exi-desel 23)

;; EXI2 AD16 scratchpad read (#xA2 -> #xAD161872)
(emit-exi-sel 23)
(emit-exi-wr 23 #xA2000000 #x35)
(emit-exi-rd4 23)
(emit (ppc-stw 4 #x14 14))
(emit-exi-desel 23)

;; ============================================================================
;; Part 2: SI Channel 0 Rumble + Poll
;; ============================================================================
(emit-li32 4 #x00400301)           ; cmd=0x40, mode=3, rumble=1
(emit (ppc-stw 4 #x00 19))         ; SIC0OUTBUF
(emit (ppc-li 4 #x0080))           ; EN0=1
(emit (ppc-stw 4 #x30 19))         ; SIPOLL
(emit (ppc-lwz 4 #x30 19))         ; read back SIPOLL
(emit (ppc-stw 4 #x1C 14))         ; save SIPOLL at +0x1C

;; Trigger immediate SI transfer for channel 0 poll+rumble (cmd=40 03 01)
(emit-li32 4 #x40030100)
(emit (ppc-stw 4 #x80 19))         ; SI_IOBUF[0..3]
(emit-li32 4 #x00030801)           ; TSTART=1, CH=0, INLNGTH=8, OUTLNGTH=3
(emit (ppc-stw 4 #x34 19))         ; SICOMCSR
(emit (ppc-lwz 4 #x80 19))         ; read back channel 0 button/stick state
(emit (ppc-stw 4 #x18 14))         ; save pad state at +0x18

;; ============================================================================
;; Part 3: AI Enable + DSP Init Mailbox (#x80544348)
;; ============================================================================
(emit (ppc-li 4 96))
(emit (ppc-stw 4 #x0C 20))         ; AIIT = 96
(emit (ppc-li 4 #x27))             ; PSTAT=1, AISFR=1 (48 kHz), AIINTMSK=1, SCRESET=1
(emit (ppc-stw 4 #x00 20))         ; AICR
(emit (ppc-lwz 4 #x00 20))         ; read back AICR (0x07)
(emit (ppc-stw 4 #x20 14))         ; save AICR at +0x20

(emit (ppc-li 4 0))
(emit (ppc-sth 4 #x0A 21))         ; DSP_CSR = 0 -> clear DSPInit & HALT
(emit (ppc-lhz 5 #x04 21))         ; DSP CPU mailbox high (0x8054)
(emit (ppc-lhz 6 #x06 21))         ; DSP CPU mailbox low  (0x4348)
(emit (ppc-sth 5 #x24 14))         ; store big-endian hi at +0x24
(emit (ppc-sth 6 #x26 14))         ; store big-endian lo at +0x26

;; Completion marker + spin
(emit-li32 4 #xB187D00E)
(emit (ppc-stw 4 #x28 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 1000)
                   (/= (gc-read32 #x00005028) #xB187D00E))
        do (gc-step-one *cpu* 1)
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  ;; Verify AI 48 kHz and 32 kHz sample counters advance deterministically
  (ai-write32 #x00 #x27) ; reset counter, 48 kHz, PSTAT=1, AIINTMSK=1
  (setq *now* (+ *now* (floor +cpu-hz+ 1000)))
  (let ((cnt48 (ai-read32 #x08)))
    (ai-write32 #x00 #x25) ; reset counter, 32 kHz, PSTAT=1, AIINTMSK=1
    (setq *now* (+ *now* (floor +cpu-hz+ 1000)))
    (let ((cnt32 (ai-read32 #x08)))
      (format t "exi-a: id=~A read=~A~%"
              (hex (gc-read32 #x00005000) 8)
              (hex (gc-read32 #x00005004) 8))
      (format t "exi-b: id=~A read=~A~%"
              (hex (gc-read32 #x00005008) 8)
              (hex (gc-read32 #x0000500C) 8))
      (format t "exi2-ad16: id=~A rw=~A~%"
              (hex (gc-read32 #x00005010) 8)
              (hex (gc-read32 #x00005014) 8))
      (format t "si: rumble=~D poll=~A pad=~A~%"
              (aref *si-rumble* 0)
              (hex (gc-read32 #x0000501C) 8)
              (hex (gc-read32 #x00005018) 8))
      (format t "ai: aicr=~A cnt48=~D cnt32=~D~%"
              (hex (gc-read32 #x00005020) 8)
              cnt48
              cnt32)
      (format t "dsp: init=~A~%"
              (hex (gc-read32 #x00005024) 8))
      (format t "done=~A unk=~D unmap=~D~%"
              (hex (gc-read32 #x00005028) 8)
              *io-unknown-count*
              *gc-unmapped*)
      (format t "batch187: done~%"))))
