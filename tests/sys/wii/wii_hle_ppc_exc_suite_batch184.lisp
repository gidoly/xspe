;;;; wii_hle_ppc_exc_suite_batch184.lisp - Wii/GC HLE/MLE Batch 184:
;;;;   Live Broadway PPC32 Exception Suite in HLE Mode:
;;;;     1. FPU Unavailable (0x800): clear MSR.FP, execute lfs -> handler
;;;;        sets SRR1.FP (#x2000) and rfi's to retry lfs + stfs.
;;;;     2. Program (0x700): execute twi 31, r0, 0 -> SRR1.TRAP (#x00020000),
;;;;        handler saves SRR1, advances SRR0 += 4, and rfi's cleanly.
;;;;     3. Trace (0xD00): set MSR.SE (#x0400) via rfi into a 2-instruction
;;;;        addi + addi sequence -> traps 0xD00 after the first instruction;
;;;;        handler clears SRR1.SE and rfi's to complete the second addi.
;;;;     4. ISI (0x400): set SR[2] = #x10000002 (N=1, VSID=2), bctrl to
;;;;        0x20000000 -> traps 0x400 with SRR1.NOEXEC (#x10000000); handler
;;;;        saves SRR0/SRR1, recovers via SRR0 := LR, and rfi's cleanly.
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
(defun ppc-mtsr (sr rs)
  (logior #x7C0001A4
          (ash (logand rs 31) 21)
          (ash (logand sr 15) 16)))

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
(setq *dol-entry* #x80004000)
(dol-boot)

;; Zero result buffer at PA 0x00005000..0x000050FF
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Pre-seed single-precision 1.0f (#x3F800000) at PA 0x00005030
(gc-write32 #x00005030 #x3F800000)

;; Install real-mode 0x400 ISI (No-Execute SR.N=1) handler
;; Uses r9..r11; preserves r12 (main result buffer VA)
(setq *asm-pc* #x00000400)
(emit (ppc-li 11 #x5000))          ; r11 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x24 11))         ; isi-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x24 11))
(emit (ppc-mfspr 10 26))           ; r10 = SRR0
(emit (ppc-stw 10 #x28 11))        ; save isi-srr0 at +0x28
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x2C 11))        ; save isi-srr1 at +0x2C
(emit (ppc-mfspr 10 8))            ; r10 = LR
(emit (ppc-mtspr 26 10))           ; SRR0 := LR (recover past bctrl)
(emit #x4C000064)                  ; rfi

;; Install real-mode 0x700 Program (twi trap) handler
(setq *asm-pc* #x00000700)
(emit (ppc-li 11 #x5000))          ; r11 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x0C 11))         ; prog-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x0C 11))
(emit (ppc-mfspr 10 26))           ; r10 = SRR0
(emit (ppc-stw 10 #x10 11))        ; save prog-srr0 at +0x10
(emit (ppc-addi 10 10 4))          ; advance SRR0 += 4 past twi
(emit (ppc-mtspr 26 10))
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x14 11))        ; save prog-srr1 at +0x14
(emit #x4C000064)                  ; rfi

;; Install real-mode 0x800 FPU Unavailable handler (lazy FP enable)
(setq *asm-pc* #x00000800)
(emit (ppc-li 11 #x5000))          ; r11 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x00 11))         ; fpu-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x00 11))
(emit (ppc-mfspr 10 26))           ; r10 = SRR0
(emit (ppc-stw 10 #x04 11))        ; save fpu-srr0 at +0x04
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x08 11))        ; save fpu-srr1 at +0x08
(emit (ppc-ori 10 10 #x2000))      ; SRR1 |= MSR.FP (#x2000)
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi (retry faulting lfs)

;; Install real-mode 0xD00 Trace (MSR.SE single-step) handler
(setq *asm-pc* #x00000D00)
(emit (ppc-li 11 #x5000))          ; r11 = result buffer PA 0x00005000
(emit (ppc-lwz 9 #x18 11))         ; trace-cnt++
(emit (ppc-addi 9 9 1))
(emit (ppc-stw 9 #x18 11))
(emit (ppc-mfspr 10 26))           ; r10 = SRR0 (next insn after traced insn)
(emit (ppc-stw 10 #x1C 11))        ; save trace-srr0 at +0x1C
(emit (ppc-mfspr 10 27))           ; r10 = SRR1
(emit (ppc-stw 10 #x20 11))        ; save trace-srr1 at +0x20
(emit (ppc-li 9 #x0400))           ; clear SRR1.SE (#x0400)
(emit (ppc-andc 10 10 9))
(emit (ppc-mtspr 27 10))
(emit #x4C000064)                  ; rfi

;; Assemble guest entry at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 12 #x80005000)          ; r12 = result buffer VA 0x80005000

;; Part 1: Clear MSR.FP, execute lfs -> traps 0x800 -> retries lfs + stfs
(emit (ppc-mfmsr 4))
(emit (ppc-li 5 #x2000))
(emit (ppc-andc 4 4 5))
(emit (ppc-mtmsr 4))               ; MSR = #x00000032 (FP=0)
(emit (ppc-lfs 1 #x30 12))         ; traps 0x800, then loads 1.0f into f1
(emit (ppc-stfs 1 #x34 12))        ; store 1.0f (#x3F800000) to +0x34

;; Part 2: Execute twi 31, r0, 0 -> traps 0x700 (SRR1.TRAP = #x00020000)
(emit (ppc-twi 31 0 0))            ; unconditional trap

;; Part 3: Enable MSR.SE=1 via rfi into 2-instruction sequence at 0x80004100
(emit (ppc-li 14 0))               ; r14 = 0
(emit-li32 4 #x80004100)
(emit (ppc-mtspr 26 4))            ; SRR0 = 0x80004100
(emit (ppc-mfmsr 4))               ; MSR = #x00002032
(emit (ppc-ori 4 4 #x0400))         ; set MSR.SE = 1 (#x00002432)
(emit (ppc-mtspr 27 4))            ; SRR1 = #x00002432
(emit #x4C000064)                  ; rfi

;; Trace target & Part 4 at VA 0x80004100 (PA 0x00004100)
(setq *asm-pc* #x00004100)
(emit (ppc-addi 14 14 #x100))      ; insn 1 (traced -> 0xD00 with SRR0=0x80004104)
(emit (ppc-addi 14 14 #x84))       ; insn 2 (runs after SE cleared -> r14=0x184)
(emit (ppc-stw 14 #x38 12))        ; store #x00000184 to +0x38

;; Part 4: SR[2] = #x10000002 (N=1, VSID=2), bctrl to 0x20000000 -> ISI 0x400
(emit-li32 4 #x10000002)
(emit (ppc-mtsr 2 4))              ; SR[2].N = 1 (no-execute)
(emit-li32 4 #x20000000)
(emit (ppc-mtspr 9 4))             ; CTR = 0x20000000
(emit #x4E800421)                  ; bctrl -> LR = 0x80004120, jumps to 0x20000000 -> ISI 0x400

;; Done marker and spin
(emit-li32 15 #xB184D00E)
(emit (ppc-stw 15 #x3C 12))        ; store done marker at +0x3C
(emit #x48000000)                  ; b 0

;; Step live Broadway PPC32 until done marker #xB184D00E or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 300)
                   (/= (gc-read32 #x0000503C) #xB184D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "fpu: cnt=~D srr1=~A val=~A~%"
          (gc-read32 #x00005000)
          (hex (gc-read32 #x00005008) 8)
          (hex (gc-read32 #x00005034) 8))
  (format t "prog: cnt=~D srr1=~A~%"
          (gc-read32 #x0000500C)
          (hex (gc-read32 #x00005014) 8))
  (format t "trace: cnt=~D srr0=~A srr1=~A val=~A~%"
          (gc-read32 #x00005018)
          (hex (gc-read32 #x0000501C) 8)
          (hex (gc-read32 #x00005020) 8)
          (hex (gc-read32 #x00005038) 8))
  (format t "isi: cnt=~D srr0=~A srr1=~A~%"
          (gc-read32 #x00005024)
          (hex (gc-read32 #x00005028) 8)
          (hex (gc-read32 #x0000502C) 8))
  (format t "done=~A unk=~D unmap=~D~%"
          (hex (gc-read32 #x0000503C) 8)
          *io-unknown-count*
          *gc-unmapped*)
  (format t "batch184: done~%"))
