;;;; wii_hle_ppc_alu_rot_xer_brx_lmw_batch212.lisp - Wii/GC HLE/MLE Batch 212:
;;;;   Live Broadway PPC32 guest execution (entry VA 0x80010000) driving:
;;;;     1) Rotate/mask & bit ops: rlwimi / rlwinm (normal + wrap-around
;;;;        MB > ME), rlwnm, cntlzw (0 -> 32, 0x80000000 -> 0, 0x00010000 -> 15).
;;;;     2) 64-bit carry/overflow & mul/div edges: addc/adde, subfc/subfe,
;;;;        addo. setting XER.OV|SO + CR0.SO, mulhw/mulhwu, divw/divwu normal
;;;;        plus divw(INT32_MIN, -1), divw(-5, 0), divw(5, 0), divwu(5, 0)
;;;;        with no trap (Broadway g750-choice semantics).
;;;;     3) Byte-reversed & load/store multiple: stwbrx/lwbrx (32-bit swap
;;;;        0x12345678 <-> 0x78563412), sthbrx/lhbrx (16-bit swap
;;;;        0xABCD <-> 0xCDAB), stmw/lmw r28..r31 save/restore.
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
(defun ppc-stw (rs d ra)
  (logior (ash 36 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-lhz (rd d ra)
  (logior (ash 40 26) (ash (logand rd 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-mfcr (rd)
  (logior #x7C000026 (ash (logand rd 31) 21)))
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

;; Rotate / mask / bit ops
(defun ppc-rlwimi (ra rs sh mb me)
  (logior (ash 20 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand sh 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))
(defun ppc-rlwinm (ra rs sh mb me)
  (logior (ash 21 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand sh 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))
(defun ppc-rlwnm (ra rs rb mb me)
  (logior (ash 23 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16)
          (ash (logand rb 31) 11) (ash (logand mb 31) 6) (ash (logand me 31) 1)))
(defun ppc-cntlzw (ra rs)
  (logior (ash 31 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (ash 26 1)))

;; XO-form arithmetic (addc/adde/subfc/subfe/add/mulhw/mulhwu/divw/divwu)
(defun ppc-xo (xo rt ra rb oe rc)
  (logior (ash 31 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16)
          (ash (logand rb 31) 11) (ash (logand oe 1) 10)
          (ash (logand xo 511) 1) (logand rc 1)))
(defun ppc-addc (rt ra rb)   (ppc-xo 10  rt ra rb 0 0))
(defun ppc-adde (rt ra rb)   (ppc-xo 138 rt ra rb 0 0))
(defun ppc-subfc (rt ra rb)  (ppc-xo 8   rt ra rb 0 0))
(defun ppc-subfe (rt ra rb)  (ppc-xo 136 rt ra rb 0 0))
(defun ppc-addo. (rt ra rb)  (ppc-xo 266 rt ra rb 1 1))
(defun ppc-mulhw (rt ra rb)  (ppc-xo 75  rt ra rb 0 0))
(defun ppc-mulhwu (rt ra rb) (ppc-xo 11  rt ra rb 0 0))
(defun ppc-divw (rt ra rb &optional (oe 0))  (ppc-xo 491 rt ra rb oe 0))
(defun ppc-divwu (rt ra rb &optional (oe 0)) (ppc-xo 459 rt ra rb oe 0))

;; Byte-reversed indexed load/store & load/store multiple
(defun ppc-x (xo rt ra rb)
  (logior (ash 31 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16)
          (ash (logand rb 31) 11) (ash (logand xo 1023) 1)))
(defun ppc-lwbrx (rt ra rb)  (ppc-x 534 rt ra rb))
(defun ppc-stwbrx (rs ra rb) (ppc-x 662 rs ra rb))
(defun ppc-lhbrx (rt ra rb)  (ppc-x 790 rt ra rb))
(defun ppc-sthbrx (rs ra rb) (ppc-x 918 rs ra rb))
(defun ppc-lmw (rt d ra)
  (logior (ash 46 26) (ash (logand rt 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))
(defun ppc-stmw (rs d ra)
  (logior (ash 47 26) (ash (logand rs 31) 21) (ash (logand ra 31) 16) (logand d #xFFFF)))

(defparameter *asm-pc* 0)
(defun emit (word)
  (gc-write32 *asm-pc* (logand word #xFFFFFFFF))
  (setq *asm-pc* (+ *asm-pc* 4))
  nil)
(defun emit-li32 (rd val)
  (emit (ppc-lis rd (logand (ash val -16) #xFFFF)))
  (emit (ppc-ori rd rd (logand val #xFFFF))))
(defun emit-clr-xer ()
  (emit (ppc-li 8 0))
  (emit (ppc-mtspr 1 8)))
(defun emit-save-xer (res-off)
  (emit (ppc-mfspr 8 1))
  (emit (ppc-stw 8 res-off 14)))
(defun emit-save-cr0 (res-off)
  (emit (ppc-mfcr 8))
  (emit (ppc-rlwinm 8 8 4 28 31))
  (emit (ppc-stw 8 res-off 14)))

(gc-reset)
(setq *dol-entry* #x80010000)
(dol-boot)

;; Zero result buffer (0x5000..0x50FF) and scratch buffer (0x6000..0x603F)
(dotimes (i 64)
  (gc-write32 (+ #x00005000 (ash i 2)) 0))
(dotimes (i 16)
  (gc-write32 (+ #x00006000 (ash i 2)) 0))

;; Assemble live Broadway PPC32 guest at VA 0x80010000 (PA 0x00010000)
(setq *asm-pc* #x00010000)
(emit-li32 14 #x80005000)           ; r14 = result buffer VA
(emit-li32 15 #x80006000)           ; r15 = scratch buffer VA

;; ---- Part 1: Rotate/Mask & Bit Ops ----
(emit-li32 1 #x12345678)
(emit (ppc-rlwinm 4 1 4 8 23))      ; normal: rotl(4) & 0x00FFFF00 = 0x00456700
(emit (ppc-stw 4 #x00 14))
(emit (ppc-rlwinm 4 1 8 24 7))      ; wrap:   rotl(8) & 0xFF0000FF = 0x34000012
(emit (ppc-stw 4 #x04 14))

(emit-li32 4 #xAABBCCDD)
(emit (ppc-rlwimi 4 1 4 8 23))      ; normal insert: 0xAA4567DD
(emit (ppc-stw 4 #x08 14))
(emit-li32 4 #xAABBCCDD)
(emit (ppc-rlwimi 4 1 8 24 7))      ; wrap insert:   0x34BBCC12
(emit (ppc-stw 4 #x0C 14))

(emit (ppc-li 2 #x24))              ; low 5 bits = 4
(emit (ppc-rlwnm 4 1 2 4 27))       ; rotl(4) & 0x0FFFFFF0 = 0x03456780
(emit (ppc-stw 4 #x10 14))

(emit (ppc-li 1 0))
(emit (ppc-cntlzw 4 1))             ; 0 -> 32
(emit (ppc-stw 4 #x14 14))
(emit-li32 1 #x80000000)
(emit (ppc-cntlzw 4 1))             ; 0x80000000 -> 0
(emit (ppc-stw 4 #x18 14))
(emit-li32 1 #x00010000)
(emit (ppc-cntlzw 4 1))             ; 0x00010000 -> 15
(emit (ppc-stw 4 #x1C 14))

;; ---- Part 2: 64-bit Carry/Overflow & Mul/Div Edges ----
;; 64-bit addc/adde: 0x00000001_FFFFFFFF + 0x00000002_00000003 = 0x00000004_00000002, CA=0
(emit-clr-xer)
(emit (ppc-li 1 1))
(emit-li32 2 #xFFFFFFFF)
(emit (ppc-li 3 2))
(emit (ppc-li 5 3))
(emit (ppc-addc 7 2 5))
(emit (ppc-adde 6 1 3))
(emit (ppc-stw 6 #x20 14))
(emit (ppc-stw 7 #x24 14))
(emit-save-xer #x28)

;; 64-bit subfc/subfe: 0x00000005_00000001 - 0x00000002_00000003 = 0x00000002_FFFFFFFE, CA=1
(emit-clr-xer)
(emit (ppc-li 1 2))
(emit (ppc-li 2 3))
(emit (ppc-li 3 5))
(emit (ppc-li 5 1))
(emit (ppc-subfc 7 2 5))
(emit (ppc-subfe 6 1 3))
(emit (ppc-stw 6 #x2C 14))
(emit (ppc-stw 7 #x30 14))
(emit-save-xer #x34)

;; addo. overflow: 0x7FFFFFFF + 1 = 0x80000000, XER=OV|SO (0xC0000000), CR0=LT|SO (9)
(emit-clr-xer)
(emit-li32 1 #x7FFFFFFF)
(emit (ppc-li 2 1))
(emit (ppc-addo. 4 1 2))
(emit (ppc-stw 4 #x38 14))
(emit-save-xer #x3C)
(emit-save-cr0 #x40)

;; mulhw / mulhwu
(emit-li32 1 #x80000000)
(emit (ppc-li 2 4))
(emit (ppc-mulhw 4 1 2))            ; (-2^31)*4 = -2^33 -> 0xFFFFFFFE
(emit (ppc-stw 4 #x44 14))
(emit (ppc-mulhwu 5 1 2))           ; (2^31)*4 = 2^33 -> 0x00000002
(emit (ppc-stw 5 #x48 14))

;; divw / divwu normal
(emit (ppc-li 1 -100))
(emit (ppc-li 2 7))
(emit (ppc-divw 4 1 2))             ; -14 = 0xFFFFFFF2
(emit (ppc-stw 4 #x4C 14))
(emit-li32 1 #xFFFFFFF0)
(emit (ppc-li 2 16))
(emit (ppc-divwu 4 1 2))            ; 0x0FFFFFFF
(emit (ppc-stw 4 #x50 14))

;; divw(INT32_MIN, -1) with OE=1 -> 0xFFFFFFFF, OV|SO, no trap
(emit-clr-xer)
(emit-li32 1 #x80000000)
(emit (ppc-li 2 -1))
(emit (ppc-divw 4 1 2 1))
(emit (ppc-stw 4 #x54 14))
(emit-save-xer #x58)

;; divw(-5, 0) with OE=1 -> 0xFFFFFFFF, OV|SO, no trap
(emit-clr-xer)
(emit (ppc-li 1 -5))
(emit (ppc-li 2 0))
(emit (ppc-divw 4 1 2 1))
(emit (ppc-stw 4 #x5C 14))
(emit-save-xer #x60)

;; divw(5, 0) with OE=1 -> 0x00000000, OV|SO, no trap
(emit-clr-xer)
(emit (ppc-li 1 5))
(emit (ppc-li 2 0))
(emit (ppc-divw 4 1 2 1))
(emit (ppc-stw 4 #x64 14))
(emit-save-xer #x68)

;; divwu(5, 0) with OE=1 -> 0x00000000, OV|SO, no trap
(emit-clr-xer)
(emit (ppc-li 1 5))
(emit (ppc-li 2 0))
(emit (ppc-divwu 4 1 2 1))
(emit (ppc-stw 4 #x6C 14))
(emit-save-xer #x70)

;; ---- Part 3: Byte-Reversed & Load/Store Multiple ----
(emit-li32 1 #x12345678)
(emit (ppc-li 2 #x10))
(emit (ppc-stwbrx 1 15 2))
(emit (ppc-lwz 4 #x10 15))          ; raw BE word = 0x78563412
(emit (ppc-stw 4 #x74 14))
(emit (ppc-lwbrx 5 15 2))           ; swapped back = 0x12345678
(emit (ppc-stw 5 #x78 14))

(emit-li32 1 #x0000ABCD)
(emit (ppc-li 2 #x20))
(emit (ppc-sthbrx 1 15 2))
(emit (ppc-lhz 4 #x20 15))          ; raw BE half = 0x0000CDAB
(emit (ppc-stw 4 #x7C 14))
(emit (ppc-lhbrx 5 15 2))           ; swapped back = 0x0000ABCD
(emit (ppc-stw 5 #x80 14))

(emit-li32 28 #x11111111)
(emit-li32 29 #x22222222)
(emit-li32 30 #x33333333)
(emit-li32 31 #x44444444)
(emit (ppc-stmw 28 0 15))
(emit (ppc-li 28 0))
(emit (ppc-li 29 0))
(emit (ppc-li 30 0))
(emit (ppc-li 31 0))
(emit (ppc-lmw 28 0 15))
(emit (ppc-stw 28 #x84 14))
(emit (ppc-stw 29 #x88 14))
(emit (ppc-stw 30 #x8C 14))
(emit (ppc-stw 31 #x90 14))

;; Done marker + spin
(emit-li32 4 #xB212D00E)
(emit (ppc-stw 4 #x94 14))
(emit #x48000000)

;; Step live Broadway PPC32 guest until done marker or step cap
(let ((steps 0))
  (declare (type u32 steps))
  (loop while (and (< steps 500)
                   (/= (gc-read32 #x00005094) #xB212D00E))
        do (gc-step-one *cpu* 1)
           (setq steps (+ steps 1)))
  (format t "rot: nm=~8,'0X wr=~8,'0X imi=~8,'0X imiw=~8,'0X wn=~8,'0X clz=~D/~D/~D~%"
          (gc-read32 #x00005000) (gc-read32 #x00005004)
          (gc-read32 #x00005008) (gc-read32 #x0000500C)
          (gc-read32 #x00005010)
          (gc-read32 #x00005014) (gc-read32 #x00005018) (gc-read32 #x0000501C))
  (format t "carry: add=~8,'0X_~8,'0X/~8,'0X sub=~8,'0X_~8,'0X/~8,'0X ov=~8,'0X/~8,'0X/cr0=~D~%"
          (gc-read32 #x00005020) (gc-read32 #x00005024) (gc-read32 #x00005028)
          (gc-read32 #x0000502C) (gc-read32 #x00005030) (gc-read32 #x00005034)
          (gc-read32 #x00005038) (gc-read32 #x0000503C) (gc-read32 #x00005040))
  (format t "muldiv: hw=~8,'0X hwu=~8,'0X dw=~8,'0X dwu=~8,'0X~%"
          (gc-read32 #x00005044) (gc-read32 #x00005048)
          (gc-read32 #x0000504C) (gc-read32 #x00005050))
  (format t "divedge: ov=~8,'0X/~8,'0X zn=~8,'0X/~8,'0X zp=~8,'0X/~8,'0X zu=~8,'0X/~8,'0X~%"
          (gc-read32 #x00005054) (gc-read32 #x00005058)
          (gc-read32 #x0000505C) (gc-read32 #x00005060)
          (gc-read32 #x00005064) (gc-read32 #x00005068)
          (gc-read32 #x0000506C) (gc-read32 #x00005070))
  (format t "brx: w=~8,'0X/~8,'0X h=~8,'0X/~8,'0X~%"
          (gc-read32 #x00005074) (gc-read32 #x00005078)
          (gc-read32 #x0000507C) (gc-read32 #x00005080))
  (format t "lmw: ~8,'0X/~8,'0X/~8,'0X/~8,'0X~%"
          (gc-read32 #x00005084) (gc-read32 #x00005088)
          (gc-read32 #x0000508C) (gc-read32 #x00005090))
  (format t "done=~8,'0X unk=~D unmap=~D~%"
          (gc-read32 #x00005094) *io-unknown-count* *gc-unmapped*)
  (format t "batch212: done~%"))
