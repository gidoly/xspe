;;;; wii_hle_ppc_di_dma_irq_mem2_spr_batch208.lisp - Wii/GC HLE/MLE Batch 208:
;;;;   Live Broadway PPC32 guest execution (entry VA 0x80010000) with a real-mode
;;;;   0x500 External Interrupt handler driving:
;;;;     1) DI Hardware Disc Read DMA & DIINT 0x500 IRQ (0xCC006000..0xCC006024):
;;;;        mount a synthetic 512-byte disc image containing "WII208!!" at offset
;;;;        0x40, enable PI_INTMR.DI (bit 2) and DISR.TCINTMASK (bit 3) and MSR.EE,
;;;;        issue DI Inquiry (0x12) into MEM1 0x00190020 (32 bytes) and DI Read
;;;;        (0xA8) from offset 0x40 into MEM1 0x00190000 (32 bytes), observe
;;;;        PI_INTSR bit 2 and DISR.TCINT in the real-mode 0x500 handler, W1C-clear
;;;;        DISR.TCINT, and verify exact 32/32-byte DMA readback plus DIMAR/DILENGTH.
;;;;     2) MEM2 64 MiB Cached vs Uncached Alias (DBAT4 0x90000000 / DBAT5 0xD0000000):
;;;;        write 0xB208FACE via cached 0x90100000, read back via uncached 0xD0100000,
;;;;        write 0xCAFE2080 via uncached 0xD0100004, read back via cached 0x90100004,
;;;;        and verify DBAT4/DBAT5 + HID4[SBE] setup.
;;;;     3) Broadway SPR Audit (PVR, HID0, HID2, L2CR, DABR, DEC, TB):
;;;;        read PVR (mfspr 287 -> 0x00087102), verify HID0/HID2/L2CR/DABR read/write
;;;;        retention (and HID2 DMAQL masking), verify DEC countdown and TB advance.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial titles.

(in-package :sys.gc)

(defun ppc-lis (rd imm)
  (logior (ash 15 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-li (rd imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (logand imm #xFFFF)))
(defun ppc-addi (rd ra imm)
  (logior (ash 14 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-ori (ra rs imm)
  (logior (ash 24 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andi-dot (ra rs imm)
  (logior (ash 28 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-cmpwi (ra simm)
  (logior (ash 11 26) (ash (logand ra 31) 16) (logand simm #xFFFF)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mfspr (rt spr)
  (let ((s (logior (ash (logand spr #x1F) 5) (logand (ash spr -5) #x1F))))
    (logior (ash 31 26) (ash (logand rt 31) 21) (ash s 11) (ash 339 1))))
(defun ppc-mtspr (spr rs)
  (let ((s (logior (ash (logand spr #x1F) 5) (logand (ash spr -5) #x1F))))
    (logior (ash 31 26) (ash (logand rs 31) 21) (ash s 11) (ash 467 1))))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-beq ()
  (let ((at *asm-pc*))
    (emit (logior (ash 16 26) (ash 12 21) (ash 2 16)))
    at))
(defun emit-bne-to (target)
  (let ((rel (logand (- target *asm-pc*) #xFFFC)))
    (emit (logior (ash 16 26) (ash 4 21) (ash 2 16) rel))))
(defun patch-bc (at target)
  (let ((old (gc-read32 at))
        (rel (logand (- target at) #xFFFC)))
    (gc-write32 at (logior (logand old #xFFFF0000) rel))
    nil))

(defun hex (v w) (format nil "~V,'0X" w v))

(defun make-batch208-disc ()
  (let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0))
        (magic "WII208!!"))
    (dotimes (i (length magic))
      (setf (aref img (+ #x40 i)) (char-code (char magic i))))
    (dotimes (i 24)
      (setf (aref img (+ #x48 i)) (logand (+ #x80 (logxor i #x5A)) #xFF)))
    img))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Mount synthetic 512-byte disc image with "WII208!!" at offset 0x40
(defparameter *b208-disc* (make-batch208-disc))
(ref-host-file-put "batch208.gcm" *b208-disc*)
(setq *ref-host-args* '("batch208.gcm"))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (di-mount-handle h #x200))

;; Zero result buffer (0x5000..0x50FF) and DMA destination buffers (0x190000..0x19003F)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (gc-write32 (+ #x00190000 (ash i 2)) 0))

;; Install real-mode 0x500 External Interrupt handler (uses r8..r12, disjoint from main r14..r22)
(setq *asm-pc* #x00000500)
(emit (ppc-li 12 #x5000))          ; r12 = result buffer PA 0x00005000
(emit (ppc-lis 11 #x0C00))
(emit (ppc-ori 11 11 #x3000))       ; r11 = PI regs PA 0x0C003000
(emit (ppc-lwz 10 #x00 11))         ; r10 = PI_INTSR

;; Check DI (bit 2 = 0x0004)
(emit (ppc-andi-dot 9 10 #x0004))
(let ((skip-di (emit-beq)))
  (emit (ppc-stw 10 #x04 12))       ; save PI_INTSR seen at +0x04
  (emit (ppc-lis 8 #x0C00))
  (emit (ppc-ori 8 8 #x6000))       ; r8 = DI regs PA 0x0C006000
  (emit (ppc-lwz 9 #x00 8))         ; r9 = DISR (0x0C006000)
  (emit (ppc-stw 9 #x00 12))        ; save DISR seen at +0x00
  (emit (ppc-li 9 #x18))            ; W1C TCINT (0x10), keep TCINTMASK (0x08)
  (emit (ppc-stw 9 #x00 8))         ; acknowledge DISR
  (emit (ppc-lwz 9 #x08 12))        ; di-irq-cnt++ at +0x08
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x08 12))
  (patch-bc skip-di *asm-pc*))

(emit #x4C000064)                   ; rfi

;; Assemble live Broadway PPC32 guest program at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)           ; r14 = result buffer VA 0x80005000
(emit-li32 18 #xCC003000)           ; r18 = PI regs VA 0xCC003000
(emit-li32 19 #xCC006000)           ; r19 = DI regs VA 0xCC006000
(emit-li32 20 #x90100000)           ; r20 = MEM2 cached VA (DBAT4 -> PA 0x10100000)
(emit-li32 21 #xD0100000)           ; r21 = MEM2 uncached VA (DBAT5 -> PA 0x10100000)

;; ============================================================================
;; Part 1: DI Hardware Disc Inquiry (0x12) + Read DMA (0xA8) + DIINT 0x500 IRQ
;; ============================================================================
(emit-li32 4 #xFFFFFFFF)
(emit (ppc-stw 4 #x00 18))          ; W1C clear all PI_INTSR bits
(emit (ppc-li 4 #x04))
(emit (ppc-stw 4 #x04 18))          ; PI_INTMR = DI (bit 2)
(emit (ppc-li 4 #x08))
(emit (ppc-stw 4 #x00 19))          ; DISR = TCINTMASK (bit 3)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))         ; MSR.EE = 1
(emit (ppc-mtmsr 4))

;; 1a. DI Inquiry (0x12000000) -> 32 bytes to MEM1 0x00190020
(emit-li32 4 #x12000000)
(emit (ppc-stw 4 #x08 19))          ; DICMDBUF0
(emit (ppc-li 4 0))
(emit (ppc-stw 4 #x0C 19))          ; DICMDBUF1
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x10 19))          ; DICMDBUF2
(emit-li32 4 #x00190020)
(emit (ppc-stw 4 #x14 19))          ; DIMAR = 0x00190020
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x18 19))          ; DILENGTH = 32
(emit (ppc-li 4 #x03))
(emit (ppc-stw 4 #x1C 19))          ; DICR = TSTART | DMA

;; Wait for real-mode 0x500 handler to serve inquiry IRQ (di-irq-cnt == 1)
(let ((wait-inq *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 1))
  (emit-bne-to wait-inq))

;; 1b. DI Read (0xA8000000) from disc offset 0x40 (cmd1 = 0x10) -> MEM1 0x00190000
(emit-li32 4 #xA8000000)
(emit (ppc-stw 4 #x08 19))          ; DICMDBUF0
(emit (ppc-li 4 #x10))
(emit (ppc-stw 4 #x0C 19))          ; DICMDBUF1 = 0x40 >> 2
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x10 19))          ; DICMDBUF2 = 32
(emit-li32 4 #x00190000)
(emit (ppc-stw 4 #x14 19))          ; DIMAR = 0x00190000
(emit (ppc-li 4 #x20))
(emit (ppc-stw 4 #x18 19))          ; DILENGTH = 32
(emit (ppc-li 4 #x03))
(emit (ppc-stw 4 #x1C 19))          ; DICR = TSTART | DMA

;; Wait for real-mode 0x500 handler to serve read IRQ (di-irq-cnt == 2)
(let ((wait-rd *asm-pc*))
  (emit (ppc-lwz 4 #x08 14))
  (emit (ppc-cmpwi 4 2))
  (emit-bne-to wait-rd))

;; Record post-IRQ DISR, PI_INTSR, DIMAR, DILENGTH, DICR, and readback words
(emit (ppc-lwz 4 #x00 19))          ; DISR after W1C (expect 00000008)
(emit (ppc-stw 4 #x0C 14))
(emit (ppc-lwz 4 #x00 18))          ; PI_INTSR after W1C (expect DI bit cleared)
(emit (ppc-stw 4 #x10 14))
(emit (ppc-lwz 4 #x14 19))          ; DIMAR after read (expect 00190020)
(emit (ppc-stw 4 #x14 14))
(emit (ppc-lwz 4 #x18 19))          ; DILENGTH after read (expect 0)
(emit (ppc-stw 4 #x18 14))
(emit (ppc-lwz 4 #x1C 19))          ; DICR after read (expect 00000002)
(emit (ppc-stw 4 #x1C 14))
(emit-li32 22 #x80190000)
(emit (ppc-lwz 4 #x00 22))          ; "WII2" = 57494932
(emit (ppc-stw 4 #x20 14))
(emit (ppc-lwz 4 #x04 22))          ; "08!!" = 30382121
(emit (ppc-stw 4 #x24 14))
(emit (ppc-lwz 4 #x20 22))          ; Inquiry word 0 = 00000002
(emit (ppc-stw 4 #x28 14))
(emit (ppc-lwz 4 #x24 22))          ; Inquiry word 1 = 20010608
(emit (ppc-stw 4 #x2C 14))

;; ============================================================================
;; Part 2: MEM2 Cached vs Uncached Alias (DBAT4 0x90000000 / DBAT5 0xD0000000)
;; ============================================================================
(emit-li32 4 #xB208FACE)
(emit (ppc-stw 4 #x00 20))          ; write cached 0x90100000
(emit (ppc-lwz 5 #x00 21))          ; read uncached 0xD0100000
(emit (ppc-stw 5 #x30 14))

(emit-li32 4 #xCAFE2080)
(emit (ppc-stw 4 #x04 21))          ; write uncached 0xD0100004
(emit (ppc-lwz 5 #x04 20))          ; read cached 0x90100004
(emit (ppc-stw 5 #x34 14))

(emit (ppc-mfspr 4 1011))           ; HID4
(emit (ppc-stw 4 #x38 14))
(emit (ppc-mfspr 4 568))            ; DBAT4U
(emit (ppc-stw 4 #x3C 14))
(emit (ppc-mfspr 4 570))            ; DBAT5U
(emit (ppc-stw 4 #x40 14))

;; ============================================================================
;; Part 3: Broadway SPR Audit (PVR, HID0, HID2, L2CR, DABR, DEC, TB)
;; ============================================================================
;; PVR (287) read-only check (attempt write, read back)
(emit-li32 4 #xDEADBEEF)
(emit (ppc-mtspr 287 4))
(emit (ppc-mfspr 4 287))            ; expect 00087102
(emit (ppc-stw 4 #x44 14))

;; HID0 (1008) reset value + toggle bit 15 (0x00008000)
(emit (ppc-mfspr 4 1008))
(emit (ppc-stw 4 #x48 14))
(emit-li32 4 #x00114464)
(emit (ppc-mtspr 1008 4))
(emit (ppc-mfspr 4 1008))
(emit (ppc-stw 4 #x4C 14))

;; HID2 (920) reset value + mask test (0xEFFFFFFF -> 0xE0FF0000)
(emit (ppc-mfspr 4 920))
(emit (ppc-stw 4 #x50 14))
(emit-li32 4 #xEFFFFFFF)
(emit (ppc-mtspr 920 4))
(emit (ppc-mfspr 4 920))
(emit (ppc-stw 4 #x54 14))

;; L2CR (1017) write/readback
(emit-li32 4 #x80000000)
(emit (ppc-mtspr 1017 4))
(emit (ppc-mfspr 4 1017))
(emit (ppc-stw 4 #x58 14))

;; DABR (1013) write/readback
(emit-li32 4 #x80005003)
(emit (ppc-mtspr 1013 4))
(emit (ppc-mfspr 4 1013))
(emit (ppc-stw 4 #x5C 14))

;; DEC (22) write & readback
(emit-li32 4 #x00100000)
(emit (ppc-mtspr 22 4))
(emit (ppc-mfspr 4 22))
(emit (ppc-stw 4 #x60 14))

;; TB (284/285 write, 268/269 read)
(emit (ppc-li 4 0))
(emit (ppc-mtspr 285 4))            ; TBU = 0
(emit (ppc-li 4 #x1000))
(emit (ppc-mtspr 284 4))            ; TBL = 0x1000
(emit (ppc-mfspr 4 268))            ; TBL read
(emit (ppc-stw 4 #x64 14))
(emit (ppc-mfspr 4 269))            ; TBU read
(emit (ppc-stw 4 #x68 14))

;; Completion marker + spin
(emit-li32 4 #xB208D00E)
(emit (ppc-stw 4 #xF0 14))
(emit #x48000000)                   ; b 0

;; Step live Broadway PPC32 with take-interrupt + run-events
(let ((steps 0)
      (di-match 0))
  (declare (type u32 steps di-match))
  (loop while (and (< steps 1000)
                   (/= (gc-read32 #x000050F0) #xB208D00E))
        do (if (= (take-interrupt *cpu*) 0)
               (gc-step-one *cpu* 1)
               (setq *now* (+ *now* 1)))
           (when (>= *now* *next-event*)
             (run-events))
           (setq steps (+ steps 1)))
  ;; Verify all 32 bytes of DI Read DMA match synthetic disc bytes at offset 0x40
  (dotimes (i 32)
    (when (= (gc-read8 (+ #x00190000 i)) (aref *b208-disc* (+ #x40 i)))
      (setq di-match (+ di-match 1))))
  (let* ((dec-v (gc-read32 #x00005060))
         (tbl-v (gc-read32 #x00005064))
         (tbu-v (gc-read32 #x00005068))
         (dec-ok (if (and (> dec-v 0) (<= dec-v #x00100000)) 1 0))
         (tb-ok (if (and (>= tbl-v #x1000) (= tbu-v 0)) 1 0)))
    (format t "di: sr=~A/~A pi=~A/~A irq=~D mar=~A len=~A cr=~A match=~D/32~%"
            (hex (gc-read32 #x00005000) 8)
            (hex (gc-read32 #x0000500C) 8)
            (hex (gc-read32 #x00005004) 8)
            (hex (gc-read32 #x00005010) 8)
            (gc-read32 #x00005008)
            (hex (gc-read32 #x00005014) 8)
            (hex (gc-read32 #x00005018) 8)
            (hex (gc-read32 #x0000501C) 8)
            di-match)
    (format t "di-data: rd=~A~A inq=~A/~A~%"
            (hex (gc-read32 #x00005020) 8)
            (hex (gc-read32 #x00005024) 8)
            (hex (gc-read32 #x00005028) 8)
            (hex (gc-read32 #x0000502C) 8))
    (format t "mem2: c2u=~A u2c=~A hid4=~A dbat4u=~A dbat5u=~A~%"
            (hex (gc-read32 #x00005030) 8)
            (hex (gc-read32 #x00005034) 8)
            (hex (gc-read32 #x00005038) 8)
            (hex (gc-read32 #x0000503C) 8)
            (hex (gc-read32 #x00005040) 8))
    (format t "spr: pvr=~A hid0=~A/~A hid2=~A/~A l2cr=~A dabr=~A dec-ok=~D tb-ok=~D~%"
            (hex (gc-read32 #x00005044) 8)
            (hex (gc-read32 #x00005048) 8)
            (hex (gc-read32 #x0000504C) 8)
            (hex (gc-read32 #x00005050) 8)
            (hex (gc-read32 #x00005054) 8)
            (hex (gc-read32 #x00005058) 8)
            (hex (gc-read32 #x0000505C) 8)
            dec-ok
            tb-ok)
    (format t "done=~A unk=~D unmap=~D~%"
            (hex (gc-read32 #x000050F0) 8)
            *io-unknown-count*
            *gc-unmapped*)
    (format t "batch208: done~%")))
