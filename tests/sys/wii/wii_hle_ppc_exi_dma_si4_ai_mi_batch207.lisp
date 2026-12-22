;;;; wii_hle_ppc_exi_dma_si4_ai_mi_batch207.lisp - Wii/GC HLE/MLE Batch 207:
;;;;   Live Broadway PPC32 guest execution (entry VA 0x80010000) driving:
;;;;     1) EXI Slot A Memory Card DMA write & readback (0xCC006800..0xCC006810):
;;;;        erase sector 0 (0xF1), page program (0xF2) 128-byte block from MEM1
;;;;        0x00180000 via EXI0 DMA, then array read (0x52) 128 bytes into MEM1
;;;;        0x00180200 via EXI0 DMA, verifying exact 128/128-byte round-trip and
;;;;        EXI0_CSR EXT bit.
;;;;     2) SI 4-channel poll & rumble mask (0xCC006400..0xCC006438):
;;;;        write SIC0..3OUTBUF (rumble bits on ch0/ch2), enable SIPOLL EN0..EN3
;;;;        (0xF0), issue immediate ch0 poll+rumble and ch1 disconnected transfer,
;;;;        verify SISR WRST/NOREP + WR flush/W1C clear, and verify 4-channel
;;;;        si-poll-field RDST0/NOREP1..3 behavior.
;;;;     3) AI volume & 48kHz/32kHz sample-rate switch (0xCC006C00..0xCC006C0C):
;;;;        write AI_VR (0x80C0), AI_IT (96), toggle AISFR between 48kHz (0x07)
;;;;        and 32kHz (0x05), read back registers.
;;;;     4) PI & MI MMIO (0xCC00302C PI_CONSOLE_TYPE, 0xCC004000+ MI):
;;;;        read PI_CONSOLE_TYPE (0x246500B1), PI_UNKNOWN (0x1FF),
;;;;        PI_BUS_STRENGTH (0x02492492), and write/readback MI_PROT0/MI_IMR/MI_ICR.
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

(defun emit-exi-wr (base-reg val cr)
  (emit-li32 4 val)
  (emit (ppc-stw 4 #x10 base-reg)) ; EXIx_DATA
  (emit (ppc-li 4 cr))
  (emit (ppc-stw 4 #x0C base-reg))) ; EXIx_CR

(defun emit-exi-sel (base-reg)
  (emit (ppc-li 4 #x0080))
  (emit (ppc-stw 4 #x00 base-reg)))
(defun emit-exi-desel (base-reg)
  (emit (ppc-li 4 #x0008))
  (emit (ppc-stw 4 #x00 base-reg)))

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)
(ref-hid-reset)
(exi-card-attach 0)

;; Zero result buffer (0x5000..0x50FF)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Fill 128-byte MemCard source page at MEM1 0x00180000; clear dest at 0x00180200
(dotimes (i 32)
  (gc-write32 (+ #x00180000 (ash i 2))
              (logior #x20700000 (ash i 8) (logxor i #xA5)))
  (gc-write32 (+ #x00180200 (ash i 2)) 0))

;; Assemble live Broadway PPC32 guest program at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)          ; r14 = result buffer VA 0x80005000
(emit-li32 18 #xCC006800)          ; r18 = EXI0 (Slot A) regs
(emit-li32 19 #xCC006400)          ; r19 = SI regs
(emit-li32 20 #xCC006C00)          ; r20 = AI regs
(emit-li32 21 #xCC003000)          ; r21 = PI regs
(emit-li32 22 #xCC004000)          ; r22 = MI regs

;; ============================================================================
;; Part 1: EXI Slot A MemCard 128-byte DMA Write (0xF2) + Readback (0x52)
;; ============================================================================
;; Erase sector 0 (0xF1 0x00 0x00)
(emit-exi-sel 18)
(emit-exi-wr 18 #xF1000000 #x25)
(emit-exi-desel 18)

;; DMA write 128 bytes from MEM1 0x00180000 to MemCard addr 0
(emit-exi-sel 18)
(emit-exi-wr 18 #xF2000000 #x05)   ; cmd 0xF2 (1 byte)
(emit-exi-wr 18 #x00000000 #x35)   ; addr 0 (4 bytes)
(emit-li32 4 #x00180000)
(emit (ppc-stw 4 #x04 18))          ; EXI0_MAR = 0x00180000
(emit (ppc-li 4 128))
(emit (ppc-stw 4 #x08 18))          ; EXI0_LENGTH = 128
(emit (ppc-li 4 #x07))              ; TSTART=1, DMA=1, RW=1 (write)
(emit (ppc-stw 4 #x0C 18))          ; EXI0_CR
(emit-exi-desel 18)

;; DMA readback 128 bytes from MemCard addr 0 into MEM1 0x00180200
(emit-exi-sel 18)
(emit-exi-wr 18 #x52000000 #x05)   ; cmd 0x52 (1 byte)
(emit-exi-wr 18 #x00000000 #x35)   ; addr 0 (4 bytes)
(emit-li32 4 #x00180200)
(emit (ppc-stw 4 #x04 18))          ; EXI0_MAR = 0x00180200
(emit (ppc-li 4 128))
(emit (ppc-stw 4 #x08 18))          ; EXI0_LENGTH = 128
(emit (ppc-li 4 #x03))              ; TSTART=1, DMA=1, RW=0 (read)
(emit (ppc-stw 4 #x0C 18))          ; EXI0_CR
(emit-exi-desel 18)

;; Record EXI0_CSR (EXT bit 12 + EXTINT bit 11 = 0x1800), first & last words
(emit (ppc-lwz 4 #x00 18))
(emit (ppc-stw 4 #x00 14))
(emit-li32 5 #x80180200)
(emit (ppc-lwz 4 #x00 5))
(emit (ppc-stw 4 #x04 14))
(emit (ppc-lwz 4 #x7C 5))
(emit (ppc-stw 4 #x08 14))

;; ============================================================================
;; Part 2: SI 4-Channel Poll & Rumble Mask (0xCC006400..0xCC006438)
;; ============================================================================
;; Write SIC0..3OUTBUF (rumble bit set on ch0 and ch2) -> sets WRST0..3
(emit-li32 4 #x00400301)
(emit (ppc-stw 4 #x00 19))          ; SIC0OUTBUF
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x0C 19))          ; SIC1OUTBUF
(emit-li32 4 #x00400301)
(emit (ppc-stw 4 #x18 19))          ; SIC2OUTBUF
(emit-li32 4 #x00400300)
(emit (ppc-stw 4 #x24 19))          ; SIC3OUTBUF

;; Enable EN0..EN3 in SIPOLL (0xF0) and read back
(emit (ppc-li 4 #x00F0))
(emit (ppc-stw 4 #x30 19))          ; SIPOLL
(emit (ppc-lwz 4 #x30 19))
(emit (ppc-stw 4 #x10 14))          ; save SIPOLL at +0x10

;; Immediate SI transfer on ch0 (cmd=40 03 01, out=3, in=8)
(emit-li32 4 #x40030100)
(emit (ppc-stw 4 #x80 19))          ; SI_IOBUF[0..3]
(emit-li32 4 #x00030801)           ; TSTART=1, CH=0, INLNGTH=8, OUTLNGTH=3
(emit (ppc-stw 4 #x34 19))          ; SICOMCSR
(emit (ppc-lwz 4 #x80 19))          ; ch0 pad hi (0x00808080)
(emit (ppc-stw 4 #x14 14))

;; Immediate SI transfer on ch1 (disconnected -> COMERR + NOREP1)
(emit-li32 4 #x40030000)
(emit (ppc-stw 4 #x80 19))
(emit-li32 4 #x00030803)           ; TSTART=1, CH=1, INLNGTH=8, OUTLNGTH=3
(emit (ppc-stw 4 #x34 19))
(emit (ppc-lwz 4 #x38 19))          ; SI_STATUS (WRST0..3 | NOREP1 = 0x10181010)
(emit (ppc-stw 4 #x18 14))

;; Flush WRST via WR (bit 31) and W1C NOREP1 (bit 19)
(emit-li32 4 #x80080000)
(emit (ppc-stw 4 #x38 19))
(emit (ppc-lwz 4 #x38 19))          ; SI_STATUS cleared (0x00000000)
(emit (ppc-stw 4 #x1C 14))

;; ============================================================================
;; Part 3: AI Volume & 48kHz / 32kHz Sample-Rate Switch (0xCC006C00..0xCC006C0C)
;; ============================================================================
(emit-li32 4 #x000080C0)
(emit (ppc-stw 4 #x04 20))          ; AI_VR = 0x80C0
(emit (ppc-lwz 4 #x04 20))
(emit (ppc-stw 4 #x20 14))
(emit (ppc-li 4 96))
(emit (ppc-stw 4 #x0C 20))          ; AI_IT = 96
(emit (ppc-lwz 4 #x0C 20))
(emit (ppc-stw 4 #x24 14))
(emit (ppc-li 4 #x27))              ; 48 kHz + PSTAT + AIINTMSK + SCRESET
(emit (ppc-stw 4 #x00 20))          ; AI_CONTROL
(emit (ppc-lwz 4 #x00 20))          ; reads 0x07
(emit (ppc-stw 4 #x28 14))
(emit (ppc-li 4 #x25))              ; 32 kHz + PSTAT + AIINTMSK + SCRESET
(emit (ppc-stw 4 #x00 20))          ; AI_CONTROL
(emit (ppc-lwz 4 #x00 20))          ; reads 0x05
(emit (ppc-stw 4 #x2C 14))

;; ============================================================================
;; Part 4: PI Console Type & MI MMIO (0xCC00302C, 0xCC004000+)
;; ============================================================================
(emit (ppc-lwz 4 #x2C 21))          ; PI_CONSOLE_TYPE (0x246500B1)
(emit (ppc-stw 4 #x30 14))
(emit (ppc-lwz 4 #x28 21))          ; PI_UNKNOWN (0x000001FF)
(emit (ppc-stw 4 #x34 14))
(emit (ppc-lwz 4 #x30 21))          ; PI_BUS_STRENGTH (0x02492492)
(emit (ppc-stw 4 #x38 14))

(emit (ppc-li 4 #x1234))
(emit (ppc-sth 4 #x00 22))          ; MI_PROT0
(emit (ppc-lhz 4 #x00 22))
(emit (ppc-sth 4 #x3C 14))
(emit (ppc-li 4 #x0005))
(emit (ppc-sth 4 #x1C 22))          ; MI_IMR
(emit (ppc-lhz 4 #x1C 22))
(emit (ppc-sth 4 #x3E 14))
(emit (ppc-li 4 #xFFFF))
(emit (ppc-sth 4 #x1E 22))          ; MI_ICR W1C
(emit (ppc-lhz 4 #x1E 22))
(emit (ppc-sth 4 #x40 14))

;; Completion marker + spin
(emit-li32 4 #xB207D00E)
(emit (ppc-stw 4 #xF0 14))
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done
(let ((steps 0)
      (exi-match 0))
  (declare (type u32 steps exi-match))
  (loop while (and (< steps 1000)
                   (/= (gc-read32 #x000050F0) #xB207D00E))
        do (gc-step-one *cpu* 1)
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  ;; Verify all 128 bytes of EXI DMA round-trip
  (dotimes (i 128)
    (when (= (gc-read8 (+ #x00180000 i)) (gc-read8 (+ #x00180200 i)))
      (setq exi-match (+ exi-match 1))))
  ;; Trigger 4-channel vblank SI poll and verify RDST0 + NOREP1..3
  (si-poll-field)
  (let ((sisr-poll (si-read32 #x38))
        (in0h (si-read32 #x04))
        (sisr-after (si-read32 #x38)))
    (format t "exi-dma: csr=~A match=~D/128 w0=~A w31=~A~%"
            (hex (gc-read32 #x00005000) 8)
            exi-match
            (hex (gc-read32 #x00005004) 8)
            (hex (gc-read32 #x00005008) 8))
    (format t "si4: poll=~A pad0=~A rumble=~D sr=~A/~A vbl=~A/~A in0=~A~%"
            (hex (gc-read32 #x00005010) 8)
            (hex (gc-read32 #x00005014) 8)
            (aref *si-rumble* 0)
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8)
            (hex sisr-poll 8)
            (hex sisr-after 8)
            (hex in0h 8))
    (format t "ai: vr=~A it=~D cr48=~A cr32=~A~%"
            (hex (gc-read32 #x00005020) 8)
            (gc-read32 #x00005024)
            (hex (gc-read32 #x00005028) 8)
            (hex (gc-read32 #x0000502C) 8))
    (format t "pi-mi: type=~A unk=~A bus=~A prot0=~A imr=~A icr=~A~%"
            (hex (gc-read32 #x00005030) 8)
            (hex (gc-read32 #x00005034) 8)
            (hex (gc-read32 #x00005038) 8)
            (hex (gc-read16 #x0000503C) 4)
            (hex (gc-read16 #x0000503E) 4)
            (hex (gc-read16 #x00005040) 4))
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x000050F0) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch207: done~%")))
