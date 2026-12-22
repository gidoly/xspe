;;;; wii_hle_ppc_isa_gqr_atomics_batch186.lisp - Wii/GC HLE/MLE Batch 186:
;;;;   Live Broadway PPC32 Commercial-Game ISA Suite:
;;;;     1. lwarx/stwcx. atomic CAS (success CR0.EQ=1, stale fail CR0.EQ=0)
;;;;        and 10-iteration atomic counter increment loop.
;;;;     2. dcbz 32-byte cache-line zeroing at 0x80005100 with intact
;;;;        adjacent guard words (#xBBBBBBBB at -4 and +32).
;;;;     3. Time base mftb/mftbu monotonicity across a 16-iteration loop.
;;;;     4. Paired-singles GQR quantized psq_l/ps_add/psq_st with s16 (scale=2)
;;;;        and u8 (scale=0), plus FPSCR rounding mode via mtfsfi/mffs.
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
(defun ppc-lwz (rd d ra)
  (logior (ash 32 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lwarx (rt ra rb)
  (logior #x7C000028
          (ash (logand rt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-stwcx. (rs ra rb)
  (logior #x7C00012D
          (ash (logand rs 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-mfcr (rd)
  (logior #x7C000026 (ash (logand rd 31) 21)))
(defun ppc-dcbz (ra rb)
  (logior #x7C0007EC
          (ash (logand ra 31) 16)
          (ash (logand rb 31) 11)))
(defun ppc-mftb (rd tbr)
  (logior #x7C0002E6
          (ash (logand rd 31) 21)
          (ash (logand tbr 31) 16)
          (ash (logand (ash tbr -5) 31) 11)))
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
(defun ppc-mtfsfi (bf u)
  (logior #xFC00010C
          (ash (logand bf 7) 23)
          (ash (logand u 15) 12)))
(defun ppc-mffs (frt)
  (logior #xFC00048E (ash (logand frt 31) 21)))
(defun ppc-stfs (fs d ra)
  (logior (ash 52 26) (ash (logand fs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stfd (fs d ra)
  (logior (ash 54 26) (ash (logand fs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-psq-l (frt d ra w i)
  (logior (ash 56 26)
          (ash (logand frt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand w 1) 15)
          (ash (logand i 7) 12)
          (logand d #xFFF)))
(defun ppc-psq-st (frt d ra w i)
  (logior (ash 60 26)
          (ash (logand frt 31) 21)
          (ash (logand ra 31) 16)
          (ash (logand w 1) 15)
          (ash (logand i 7) 12)
          (logand d #xFFF)))
(defun ppc-ps-add (frt fra frb)
  (logior (ash 4 26)
          (ash (logand frt 31) 21)
          (ash (logand fra 31) 16)
          (ash (logand frb 31) 11)
          (ash 21 1)))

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

;; Zero result/scratch buffers at PA 0x00005000..0x000052FF
(dotimes (i 192)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))

;; Seed Part 1 atomic CAS target at PA 0x00005000
(gc-write32 #x00005000 #x18600000)

;; Seed Part 2 dcbz cache line (PA 0x00005100..0x0000511C) and guard words
(gc-write32 #x000050FC #xBBBBBBBB)
(dotimes (i 8)
  (gc-write32 (+ #x00005100 (ash i 2)) #xAAAAAAAA))
(gc-write32 #x00005120 #xBBBBBBBB)

;; Seed Part 4 paired-singles quantized inputs at PA 0x00005200
;; s16 scale=2: (20, -12) -> (5.0, -3.0), (8, 28) -> (2.0, 7.0)
(gc-write32 #x00005200 #x0014FFF4)
(gc-write32 #x00005204 #x0008001C)
;; u8 scale=0: (100, 150) -> (100.0, 150.0)
(gc-write32 #x00005210 #x64960000)

;; Assemble live Broadway PPC32 guest code at VA 0x80004000 (PA 0x00004000)
(setq *asm-pc* #x00004000)
(emit-li32 12 #x80005000)          ; r12 = result buffer VA

;; --- Part 1: lwarx/stwcx. CAS + stale fail + 10-iteration atomic loop ---
(emit (ppc-lwarx 4 0 12))           ; r4 = #x18600000, reserve 0x80005000
(emit (ppc-addi 4 4 1))             ; r4 = #x18600001
(emit (ppc-stwcx. 4 0 12))          ; succeeds: CR0.EQ=1, [0x5000]=#x18600001
(emit (ppc-mfcr 5))
(emit (ppc-stw 5 #x04 12))          ; save CR after success (#x20000000)

(emit (ppc-addi 4 4 9))             ; r4 = #x1860000A (must NOT be stored)
(emit (ppc-stwcx. 4 0 12))          ; no reservation -> CR0.EQ=0, memory unchanged
(emit (ppc-mfcr 5))
(emit (ppc-stw 5 #x08 12))          ; save CR after fail (#x00000000)

(emit (ppc-li 6 10))
(emit (ppc-mtspr 9 6))              ; CTR = 10
(emit (ppc-addi 7 12 #x0C))         ; r7 = &counter (0x8000500C)
;; loop (4 insns):
(emit (ppc-lwarx 8 0 7))
(emit (ppc-addi 8 8 1))
(emit (ppc-stwcx. 8 0 7))
(emit #x4082FFF4)                   ; bne loop (-12)
(emit #x4200FFF0)                   ; bdnz loop (-16)

;; --- Part 2: dcbz 32-byte cache-line zeroing at 0x80005100 ---
(emit-li32 15 #x80005100)
(emit (ppc-dcbz 0 15))              ; zero 0x80005100..0x8000511F

;; --- Part 3: Time Base mftb/mftbu monotonicity across 16-iter loop ---
(emit (ppc-mftb 18 269))            ; r18 = TBU
(emit (ppc-mftb 19 268))            ; r19 = TB (t0)
(emit (ppc-li 6 16))
(emit (ppc-mtspr 9 6))              ; CTR = 16
(emit (ppc-li 17 0))
;; tb_loop (2 insns):
(emit (ppc-addi 17 17 1))
(emit #x4200FFF8)                   ; bdnz tb_loop (-8)
(emit (ppc-mftb 20 268))            ; r20 = TB (t1)
(emit (ppc-stw 18 #x10 12))
(emit (ppc-stw 19 #x14 12))
(emit (ppc-stw 20 #x18 12))

;; --- Part 4: HID2 + GQR1 (s16, scale=2) + GQR2 (u8, scale=0) + FPSCR ---
(emit (ppc-mfmsr 4))
(emit (ppc-ori 4 4 #x2000))          ; ensure MSR.FP = 1
(emit (ppc-mtmsr 4))
(emit-li32 4 #xA0000000)            ; HID2.LSQE | HID2.PSE
(emit (ppc-mtspr 920 4))
(emit (ppc-mfspr 5 920))
(emit (ppc-stw 5 #x20 12))          ; save HID2 readback

(emit-li32 4 #x02070207)            ; GQR1: st/ld s16 (7), scale=2 (/4, *4)
(emit (ppc-mtspr 913 4))
(emit-li32 4 #x00040004)            ; GQR2: st/ld u8 (4), scale=0
(emit (ppc-mtspr 914 4))

(emit-li32 16 #x80005200)
(emit (ppc-psq-l 1 0 16 0 1))       ; f1 = (5.0, -3.0)
(emit (ppc-psq-l 2 4 16 0 1))       ; f2 = (2.0,  7.0)
(emit (ppc-ps-add 3 1 2))           ; f3 = (7.0,  4.0)
(emit (ppc-psq-st 3 8 16 0 1))      ; [0x5208] = s16(28, 16) = #x001C0010
(emit (ppc-stfs 3 #x0C 16))         ; [0x520C] = 7.0f = #x40E00000

(emit (ppc-psq-l 4 #x10 16 0 2))    ; f4 = (100.0, 150.0)
(emit (ppc-ps-add 5 4 3))           ; f5 = (107.0, 154.0)
(emit (ppc-psq-st 5 #x14 16 0 2))   ; [0x5214] = u8(107, 154) = #x6B9A0000

;; FPSCR rounding mode round-toward-zero (RN=1) via mtfsfi/mffs, then restore RNE
(emit (ppc-mtfsfi 7 1))
(emit (ppc-mffs 6))
(emit (ppc-stfd 6 #x18 16))         ; low word at PA 0x0000521C
(emit (ppc-mtfsfi 7 0))

;; Done marker and spin
(emit-li32 21 #xB186D00E)
(emit (ppc-stw 21 #x3C 12))
(emit #x48000000)                   ; b 0

;; Step live Broadway PPC32 until done marker #xB186D00E or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 400)
                   (/= (gc-read32 #x0000503C) #xB186D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (let ((zero-ok 1))
    (dotimes (i 8)
      (when (/= (gc-read32 (+ #x00005100 (ash i 2))) 0)
        (setq zero-ok 0)))
    (let ((t0 (gc-read32 #x00005014))
          (t1 (gc-read32 #x00005018)))
      (format t "atomic: cas=~A cr_ok=~A cr_fail=~A cnt=~D~%"
              (hex (gc-read32 #x00005000) 8)
              (hex (gc-read32 #x00005004) 8)
              (hex (gc-read32 #x00005008) 8)
              (gc-read32 #x0000500C))
      (format t "dcbz: zero_ok=~D guard_lo=~A guard_hi=~A~%"
              zero-ok
              (hex (gc-read32 #x000050FC) 8)
              (hex (gc-read32 #x00005120) 8))
      (format t "tb: tbu=~D mono=~D~%"
              (gc-read32 #x00005010)
              (if (> t1 t0) 1 0))
      (format t "psq: hid2=~A s16=~A f3=~A u8=~A rn=~D~%"
              (hex (gc-read32 #x00005020) 8)
              (hex (gc-read32 #x00005208) 8)
              (hex (gc-read32 #x0000520C) 8)
              (hex (gc-read32 #x00005214) 8)
              (logand (gc-read32 #x0000521C) 3))
      (format t "done=~A unk=~D unmap=~D~%"
              (hex (gc-read32 #x0000503C) 8)
              *io-unknown-count*
              *gc-unmapped*)
      (format t "batch186: done~%"))))
