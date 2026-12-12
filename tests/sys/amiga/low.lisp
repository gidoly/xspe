;;;; low.lisp - Amiga 500 evaluated and lowered to C: real 68000 machine code drives the Agnus
;;;; Blitter, Agnus Copper raster colour splits, Denise bitplane output and Paula VERTB IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.amiga)

(declaim (type (simple-array u16 (62)) *ami-main*)
         (type (simple-array u16 (12)) *ami-vbl*))

;; 68000 main routine at 010000h:
;; - Stores DENISEID ($DFF07C.W) at $030000.W
;; - Blits a 32x64 solid white block into Bitplane 1 ($020000): BLTCON0=01FFh, BLTDPT=020000h, BLTDMOD=36, BLTSIZE=(64<<6)|2
;; - Installs Copper list ($018000) into COP1LC ($DFF080.L), enables BPLCON0=1200h (1 bpl), DMACON=83C0h, INTENA=C020h
;; - Writes sentinel $600D600D at $030008.L and loops on STOP #$2000
(defparameter *ami-main*
  (make-array 62 :element-type 'u16 :initial-contents
    '(#x33F9 #x00DF #xF07C #x0003 #x0000 ; MOVE.W $DFF07C, $030000 (DENISEID)
      ;; Blitter: fill 32x64 rectangle (2 words x 64 rows, modulo 36) at $020000
      #x33FC #x01FF #x00DF #xF040       ; MOVE.W #$01FF, $DFF040 (BLTCON0: USED, LF=FFh)
      #x33FC #x0000 #x00DF #xF042       ; MOVE.W #$0000, $DFF042 (BLTCON1)
      #x23FC #x0002 #x0000 #x00DF #xF054 ; MOVE.L #$00020000, $DFF054 (BLTDPTH/L)
      #x33FC #x0024 #x00DF #xF066       ; MOVE.W #36, $DFF066 (BLTDMOD)
      #x33FC #x1002 #x00DF #xF058       ; MOVE.W #$1002, $DFF058 (BLTSIZE: 64x2 words)
      ;; Install Copper list at $018000, 1 bitplane, enable DMA & VERTB IRQ
      #x23FC #x0001 #x8000 #x00DF #xF080 ; MOVE.L #$00018000, $DFF080 (COP1LC)
      #x33FC #x0000 #x00DF #xF088       ; MOVE.W #0, $DFF088 (COPJMP1)
      #x33FC #x1200 #x00DF #xF100       ; MOVE.W #$1200, $DFF100 (BPLCON0: 1 bitplane)
      #x33FC #x0000 #x00DF #xF108       ; MOVE.W #0, $DFF108 (BPL1MOD)
      #x33FC #x83C0 #x00DF #xF096       ; MOVE.W #$83C0, $DFF096 (DMACON: SET|DMA|BPL|COP|BLT)
      #x33FC #xC020 #x00DF #xF09A       ; MOVE.W #$C020, $DFF09A (INTENA: SET|INTEN|VERTB)
      #x23FC #x600D #x600D #x0003 #x0008 ; MOVE.L #$600D600D, $030008 (sentinel)
      #x4E72 #x2000                     ; STOP #$2000
      #x60FA)))                         ; BRA.S -6

;; Level-3 autovector ($00006C) VERTB handler at 010200h:
;; - Acknowledges VERTB in INTREQ ($DFF09C = $0020)
;; - Increments VBlank counter at $030004.L
;; - RTE
(defparameter *ami-vbl*
  (make-array 12 :element-type 'u16 :initial-contents
    '(#x33FC #x0020 #x00DF #xF09C       ; MOVE.W #$0020, $DFF09C (clear VERTB req)
      #x52B9 #x0003 #x0004             ; ADDQ.L #1, $030004
      #x4E73                           ; RTE
      #x4E71 #x4E71 #x4E71 #x4E71)))

(define-entry main "main" ()
  (amiga-reset)
  ;; Clear Chip RAM used by program, bitplane and results
  (dotimes (i #x40000) (mem-write 8 i 0))
  ;; Load 68000 main routine (010000h) and Level-3 VERTB ISR (010200h)
  (dotimes (i (length *ami-main*)) (ami-write16 (+ #x010000 (* i 2)) (aref *ami-main* i)))
  (dotimes (i (length *ami-vbl*))  (ami-write16 (+ #x010200 (* i 2)) (aref *ami-vbl* i)))
  (ami-write32 #x00006C #x010200)       ; Level-3 autovector
  ;; Copper list at 018000h: reload BPL1PT=020000h, blue sky / white fg, red at line 140, green at line 220
  (ami-write16 #x018000 #x00E0) (ami-write16 #x018002 #x0002) ; BPL1PTH = 0002h
  (ami-write16 #x018004 #x00E2) (ami-write16 #x018006 #x0000) ; BPL1PTL = 0000h
  (ami-write16 #x018008 #x0180) (ami-write16 #x01800A #x000F) ; COLOR00 = blue
  (ami-write16 #x01800C #x0182) (ami-write16 #x01800E #x0FFF) ; COLOR01 = white
  (ami-write16 #x018010 #x8C01) (ami-write16 #x018012 #xFF00) ; WAIT vpos=140
  (ami-write16 #x018014 #x0180) (ami-write16 #x018016 #x0F00) ; COLOR00 = red
  (ami-write16 #x018018 #xDC01) (ami-write16 #x01801A #xFF00) ; WAIT vpos=220
  (ami-write16 #x01801C #x0180) (ami-write16 #x01801E #x00F0) ; COLOR00 = green
  (ami-write16 #x018020 #xFFFF) (ami-write16 #x018022 #xFFFE) ; END
  (setq *ami-entry* #x010000 *ami-image-kind* 1 *insn-limit* 0)
  (amiga-boot)
  (dotimes (f 3)
    (setq *frame-limit* (+ *frames* 1) *amiga-stop* 0)
    (amiga-run))
  (let ((sz (amiga-size))
        (h (amiga-frame-hash)))
    (declare (type u32 sz) (type u64 h))
    (say 0 "amiga: stop " (udec *amiga-stop*) " frames " (udec *frames*)
         " blits " (udec *blits-run*) " copper " (udec *cop-insns*))
    (say 0 "size " (udec (ldb (byte 16 0) sz)) "x" (udec (ldb (byte 16 16) sz))
         " hash " (hex h 16))
    (say 0 "denise " (hex (ami-peek16 #x030000) 4)
         " vbl " (udec (ami-peek32 #x030004))
         " sentinel " (hex (ami-peek32 #x030008) 8))
    (say 0 "pixels " (hex (screen-pixel 10 10) 6) " " (hex (screen-pixel 100 10) 6) " "
         (hex (screen-pixel 100 120) 6) " " (hex (screen-pixel 100 200) 6))
    (say 0 "unmapped " (udec *ami-unmapped*)))
  0)
