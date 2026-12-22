;;;; wii_hle_ppc_exceptions_traps_batch213.lisp - Wii/GC HLE/MLE Batch 213:
;;;;   Live Broadway PPC32 Exception & Trap Chaining Suite:
;;;;     1. twi/tw Trap (0x700): SRR1 bit 14 (#x00020000) via twi 31, r0, 0
;;;;        and tw 4, r5, r5 (plus non-trapping tw 1, r5, r5).
;;;;     2. Illegal Instruction (0x700): SRR1 bit 12 (#x00080000) via #x00000000.
;;;;     3. Privileged Instruction (0x700): SRR1 bit 13 (#x00040000) via
;;;;        mfspr PVR (SPR 287) with MSR.PR=1; handler clears SRR1.PR.
;;;;     4. FPU Unavailable (0x800): clear MSR.FP, execute lfs -> handler
;;;;        sets SRR1.FP (#x2000) and rfi's to retry lfs + stfs.
;;;;     5. Decrementer (0x900): set MSR.EE=1 and write DEC := #xFFFFFFFF ->
;;;;        interrupt fires 0x900; handler clears SRR1.EE and rfi's.
;;;;     6. System Call (0xC00): execute sc -> SRR0=pc+4; handler sets r3.
;;;;     7. Single-Step Trace (0xD00): set MSR.SE=1 via rfi into 2-insn addi
;;;;        sequence -> traps 0xD00 after first insn; handler clears SRR1.SE.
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
(defun ppc-andis. (ra rs imm)
  (logior (ash 29 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand imm #xFFFF)))
(defun ppc-andc (ra rs rb)
  (logior #x7C000078
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lfs (fd d ra)
  (logior (ash 48 26) (ash (logand fd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfs (fs d ra)
  (logior (ash 52 26) (ash (logand fs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-twi (to ra si)
  (logior (ash 3 26) (ash (logand to 31) 21) (ash (logand ra 31) 16) (logand si #xFFFF)))
(defun ppc-tw (to ra rb)
  (logior #x7C000008
          (ash (logand to 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-beq (byte-off)
  (logior #x41820000 (logand byte-off #xFFFC)))
(defun ppc-b (byte-off)
  (logior #x48000000 (logand byte-off #x03FFFFFC)))
(defun ppc-mfmsr (rd)
  (logior #x7C0000A6 (ash (logand rd 31) 21)))
(defun ppc-mtmsr (rs)
  (logior #x7C000124 (ash (logand rs 31) 21)))
(defun ppc-mfspr (rd spr)
  (logior #x7C0002A6
          (ash (logand rd 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))
(defun ppc-mtspr (spr rs)
  (logior #x7C0003A6
          (ash (logand rs 31) 21)
          (ash (logand spr 31) 16)
          (ash (logand (ash spr -5) 31) 11)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))

(defun hex (v w) (format nil "~V,'0X" w v))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer at PA 0x00005000..0x000050FF
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Pre-seed single-precision 1.0f (#x3F800000) at PA 0x00005060
(gc-write32 #x00005060 #x3F800000)

;; Install real-mode 0x700 Program handler (TRAP / ILL / PRIV)
;; Buffer slots (PA 0x5000):
;;   +0x00 trap-cnt  +0x04 trap-srr1
;;   +0x08 ill-cnt   +0x0C ill-srr1
;;   +0x10 priv-cnt  +0x14 priv-srr1
(setq *asm-pc* #x00000700)
(emit (ppc-li 11 #x5000))          ; r11 = result buffer PA 0x00005000
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-mfspr 9 26))            ; r9  = SRR0
(emit (ppc-addi 9 9 4))            ; advance SRR0 += 4 past faulting insn
(emit (ppc-mtspr 26 9))
;; Case 1: TRAP (SRR1 bit 14 = #x00020000)
(emit (ppc-andis. 8 10 #x0002))
(let ((beq-pc *asm-pc*))
  (emit 0)                         ; patched to beq next
  (emit (ppc-lwz 9 #x00 11))
  (emit (ppc-addi 9 9 1))
  (emit (ppc-stw 9 #x00 11))
  (emit (ppc-stw 10 #x04 11))
  (let ((b-done-trap *asm-pc*))
    (emit 0)                       ; patched to b done
    (let ((ill-pc *asm-pc*))
      (gc-write32 beq-pc (ppc-beq (- ill-pc beq-pc)))
      ;; Case 2: ILL (SRR1 bit 12 = #x00080000)
      (emit (ppc-andis. 8 10 #x0008))
      (let ((beq2-pc *asm-pc*))
        (emit 0)                   ; patched to beq priv
        (emit (ppc-lwz 9 #x08 11))
        (emit (ppc-addi 9 9 1))
        (emit (ppc-stw 9 #x08 11))
        (emit (ppc-stw 10 #x0C 11))
        (let ((b-done-ill *asm-pc*))
          (emit 0)                 ; patched to b done
          (let ((priv-pc *asm-pc*))
            (gc-write32 beq2-pc (ppc-beq (- priv-pc beq2-pc)))
            ;; Case 3: PRIV (SRR1 bit 13 = #x00040000)
            (emit (ppc-andis. 8 10 #x0004))
            (let ((beq3-pc *asm-pc*))
              (emit 0)             ; patched to beq done
              (emit (ppc-lwz 9 #x10 11))
              (emit (ppc-addi 9 9 1))
              (emit (ppc-stw 9 #x10 11))
              (emit (ppc-stw 10 #x14 11))
              (emit (ppc-li 8 #x4000)) ; clear SRR1.PR (#x4000) to return in supervisor mode
              (emit (ppc-andc 10 10 8))
              (emit (ppc-mtspr 27 10))
              (let ((done-pc *asm-pc*))
                (gc-write32 b-done-trap (ppc-b (- done-pc b-done-trap)))
                (gc-write32 b-done-ill (ppc-b (- done-pc b-done-ill)))
                (gc-write32 beq3-pc (ppc-beq (- done-pc beq3-pc)))
                (emit #x4C000064))))))))) ; rfi

;; Install real-mode 0x800 FPU Unavailable handler (lazy FP enable)
(setq *asm-pc* #x00000800)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x18 11))         ; fpu-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x18 11))
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x1C 11))        ; save fpu-srr1 at +0x1C
(emit (ppc-ori 10 10 #x2000))      ; SRR1 |= MSR.FP (#x2000)
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi (retry faulting lfs)

;; Install real-mode 0x900 Decrementer handler
(setq *asm-pc* #x00000900)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x20 11))         ; dec-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x20 11))
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x24 11))        ; save dec-srr1 at +0x24
(emit (ppc-li 8 #x8000))           ; clear SRR1.EE (#x8000)
(emit (ppc-andc 10 10 8))
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi

;; Install real-mode 0xC00 System Call (sc) handler
(setq *asm-pc* #x00000C00)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x28 11))         ; sc-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x28 11))
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x2C 11))        ; save sc-srr1 at +0x2C
(emit-li32 3 #x0C005CA1)           ; return sentinel in r3
(emit #x4C000064)                  ; rfi (SRR0 is already pc + 4)

;; Install real-mode 0xD00 Trace (MSR.SE single-step) handler
(setq *asm-pc* #x00000D00)
(emit (ppc-li 11 #x5000))
(emit (ppc-lwz 9 #x34 11))         ; trace-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x34 11))
(emit (ppc-mfspr 10 26))           ; r10 = SRR0 (next insn after traced insn)
(emit (ppc-stw 10 #x38 11))        ; save trace-srr0 at +0x38
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x3C 11))        ; save trace-srr1 at +0x3C
(emit (ppc-li 9 #x0400))           ; clear SRR1.SE (#x0400)
(emit (ppc-andc 10 10 9))
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi

;; Assemble guest entry at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 12 #x80005000)          ; r12 = result buffer VA 0x80005000

;; 1. Trap: twi 31, r0, 0 and tw 4, r5, r5 (plus non-trapping tw 1, r5, r5)
(emit (ppc-twi 31 0 0))            ; 0x700 TRAP (#x00020000)
(emit (ppc-li 5 #x1234))
(emit (ppc-tw 1 5 5))              ; false condition (unsigned > on equal): no trap
(emit (ppc-tw 4 5 5))              ; EQ condition: 0x700 TRAP (#x00020000)

;; 2. Illegal instruction: #x00000000
(emit #x00000000)                  ; 0x700 ILL (#x00080000)

;; 3. Switch to user mode (MSR.PR=1) via rfi to 0x80010080
(emit-li32 4 #x80010080)
(emit (ppc-mtspr 26 4))            ; SRR0 = 0x80010080
(emit (ppc-mfmsr 4))               ; MSR = #x00002032
(emit (ppc-ori 4 4 #x4000))         ; set MSR.PR = 1 (#x00006032)
(emit (ppc-mtspr 27 4))            ; SRR1 = #x00006032
(emit #x4C000064)                  ; rfi

;; User-mode target at VA 0x80010080 (PA 0x00010080)
(setq *asm-pc* #x00010080)
(emit (ppc-mfspr 4 287))           ; mfspr PVR in user mode -> 0x700 PRIV (#x00040000)

;; Back in supervisor mode (handler cleared SRR1.PR)
;; 4. FPU Unavailable (0x800): clear MSR.FP, execute lfs -> retry + stfs
(emit (ppc-mfmsr 4))
(emit (ppc-li 5 #x2000))
(emit (ppc-andc 4 4 5))
(emit (ppc-mtmsr 4))               ; MSR = #x00000032 (FP=0)
(emit (ppc-lfs 1 #x60 12))         ; traps 0x800, then loads 1.0f into f1
(emit (ppc-stfs 1 #x64 12))        ; store 1.0f (#x3F800000) to +0x64

;; 5. Decrementer (0x900): enable MSR.EE=1, write positive DEC then #xFFFFFFFF (0->1 bit 31)
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x8000))         ; MSR = #x0000A032 (EE=1)
(emit (ppc-mtmsr 4))
(emit (ppc-li 4 1))                ; r4 = 1 (bit 31 clear)
(emit (ppc-mtspr 22 4))            ; DEC := 1 (clear bit 31)
(emit (ppc-li 4 -1))               ; r4 = #xFFFFFFFF (bit 31 set)
(emit (ppc-mtspr 22 4))            ; DEC := #xFFFFFFFF (0->1 bit 31 -> *dec-pending* = 1)
(emit #x60000000)                  ; nop (0x900 fires before this)

;; 6. System Call (0xC00): sc
(emit (ppc-li 3 0))
(emit #x44000002)                  ; sc -> 0xC00
(emit (ppc-stw 3 #x30 12))         ; store sc return sentinel at +0x30

;; 7. Enable MSR.SE=1 via rfi into 2-instruction sequence at 0x80010100
(emit (ppc-li 14 0))
(emit-li32 4 #x80010100)
(emit (ppc-mtspr 26 4))            ; SRR0 = 0x80010100
(emit (ppc-mfmsr 4))               ; MSR = #x00002032
(emit (ppc-ori 4 4 #x0400))         ; set MSR.SE = 1 (#x00002432)
(emit (ppc-mtspr 27 4))            ; SRR1 = #x00002432
(emit #x4C000064)                  ; rfi

;; Trace target at VA 0x80010100 (PA 0x00010100)
(setq *asm-pc* #x00010100)
(emit (ppc-addi 14 14 #x200))      ; insn 1 (traced -> 0xD00 with SRR0=0x80010104)
(emit (ppc-addi 14 14 #x13))       ; insn 2 (runs after SE cleared -> r14=0x213)
(emit (ppc-stw 14 #x40 12))        ; store #x00000213 to +0x40

;; Done marker and spin
(emit-li32 15 #xB213D00E)
(emit (ppc-stw 15 #x70 12))        ; store done marker at +0x70
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 (with interrupt delivery for DEC 0x900)
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 400)
                   (/= (gc-read32 #x00005070) #xB213D00E))
        do (setq *now* (+ *now* 12))
           (run-events)
           (when (= (take-interrupt *cpu*) 0)
             (gc-step-one *cpu* 1))
           (setq steps (+ steps 1)))
  (format t "trap: cnt=~D srr1=~A~%"
          (gc-read32 #x00005000)
          (hex (gc-read32 #x00005004) 8))
  (format t "ill: cnt=~D srr1=~A~%"
          (gc-read32 #x00005008)
          (hex (gc-read32 #x0000500C) 8))
  (format t "priv: cnt=~D srr1=~A~%"
          (gc-read32 #x00005010)
          (hex (gc-read32 #x00005014) 8))
  (format t "fpu: cnt=~D srr1=~A val=~A~%"
          (gc-read32 #x00005018)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005064) 8))
  (format t "dec: cnt=~D srr1=~A~%"
          (gc-read32 #x00005020)
          (hex (gc-read32 #x00005024) 8))
  (format t "sc: cnt=~D srr1=~A ret=~A~%"
          (gc-read32 #x00005028)
          (hex (gc-read32 #x0000502C) 8)
          (hex (gc-read32 #x00005030) 8))
  (format t "trace: cnt=~D srr0=~A srr1=~A val=~A~%"
          (gc-read32 #x00005034)
          (hex (gc-read32 #x00005038) 8)
          (hex (gc-read32 #x0000503C) 8)
          (hex (gc-read32 #x00005040) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x00005070) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch213: done~%"))
