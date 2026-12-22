;;;; vi.lisp - the video interface: its registers, the half-lines of each field, the display interrupts, the XFB it shows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [DOLPHIN] Source/Core/Core/HW/VideoInterface.cpp and .h. The
;;;; registers at 0C002000h are 16 bits each (a 32-bit access is two of
;;;; them, the high one first), kept as written in *VI-REGS* (64 halfwords)
;;;; but where an access acts:
;;;;
;;;;   00 VTR   EQU (bits 0-3, equalization in half-lines), ACV (4-13, the
;;;;            active lines of a field)
;;;;   02 DCR   ENB (0), RST (1: the interrupts cleared, then 0), NIN (2,
;;;;            non-interlaced), FMT (8-9)
;;;;   04 HTR0  HLW (bits 0-9 of its 32 bits: a half-line's width in samples)
;;;;   0C VTO, 10 VTE  the odd and even fields' PRB (bits 0-9) and PSB
;;;;            (16-25), pre- and post-blanking in half-lines
;;;;   1C TFBL, 24 BFBL  the top and bottom fields' XFB: FBB (bits 0-23), the
;;;;            address, shifted left 5 when the field's POFF (bit 28) is set
;;;;   2C VCT, 2E HCT  the beam: 1 + the half-line / 2, and the sample
;;;;   30, 34, 38, 3C  DI0-DI3: HCT (bits 0-10), VCT (16-26), IR_MASK (28),
;;;;            IR_INT (31); the interrupt's status is written as it is
;;;;   48 the picture: STD (bits 0-7, the stride in 16-pixel units), WPL
;;;;            (8-14, the width in 16-pixel units)
;;;;   6C the clock (bit 0: 54 MHz, else 27 MHz)
;;;;
;;;; A field has 3 EQU + PRB + 2 ACV + PSB half-lines; a sample is
;;;; 2 * 486 MHz / the clock core cycles, a half-line HLW samples. The VI
;;;; counts half-lines over both fields (VI-HALF-LINE, an event each): at
;;;; the last active half-line of a field the field is done (*FRAMES*, the
;;;; picture, the pads' poll, present.lisp and si.lisp); DIn's IR_INT is
;;;; set when the count reaches its line (VCT = 1 + half-line / 2, its half
;;;; by HCT > HLW), and the VI's line to the PI is any IR_INT with its
;;;; IR_MASK. The reset state is the one [DOLPHIN]'s Preset gives an NTSC
;;;; console (the IPL leaves the VI running). Not described (a gap): the
;;;; latches, the filter, the 3D mode's right buffers, the border and the
;;;; DTV status (each read as written).

(in-package :sys.gc)

(declaim (type (simple-array (unsigned-byte 16) (64)) *vi-regs*)
         (type u32 *vi-half-line* *vi-said*) (type u64 *vi-line-start*))
(defparameter *vi-regs* (make-array 64 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *vi-half-line* 0)        ; the half-line now, from the odd field's first
(defparameter *vi-line-start* 0)       ; the cycle the present line began
(defparameter *vi-said* 0)

(defmacro vi-reg (off) `(aref *vi-regs* (ash ,off -1)))
(defmacro vi-reg32 (off) `(logior (ash (vi-reg ,off) 16) (vi-reg (+ ,off 2))))

(defun vi-equ () (logand (vi-reg #x00) #xF))
(defun vi-acv () (logand (ash (vi-reg #x00) -4) #x3FF))
(defun vi-hlw () (logand (vi-reg32 #x04) #x3FF))
(defun vi-prb (off) (declare (type u32 off)) (logand (vi-reg32 off) #x3FF))
(defun vi-psb (off) (declare (type u32 off)) (logand (ash (vi-reg32 off) -16) #x3FF))

(defun vi-half-lines-odd () (+ (* 3 (vi-equ)) (vi-prb #x0C) (* 2 (vi-acv)) (vi-psb #x0C)))
(defun vi-half-lines-even () (+ (* 3 (vi-equ)) (vi-prb #x10) (* 2 (vi-acv)) (vi-psb #x10)))

(defun vi-ticks-per-half-line ()
  "core cycles a half-line: HLW samples of 2 * +cpu-hz+ / the VI's clock ([DOLPHIN] GetTicksPerHalfLine);
   a timing with no half-line (HLW 0) takes the IPL's 429, said once"
  (let ((sample (floor (* 2 +cpu-hz+) (if (= (logand (vi-reg #x6C) 1) 1) 54000000 27000000)))
        (hlw (vi-hlw)))
    (declare (type u32 sample hlw))
    (when (= hlw 0)
      (when (= (logand *vi-said* 1) 0)
        (setq *vi-said* (logior *vi-said* 1))
        (say 1 "vi: HLW 0 gives no half-line: the timing takes the IPL's HLW of 429"))
      (setq hlw 429))
    (* sample hlw)))

(defun vi-total-half-lines ()
  "the half-lines of both fields; a timing of none (all zero) takes the IPL's 1050, said once"
  (let ((n (+ (vi-half-lines-odd) (vi-half-lines-even))))
    (declare (type u32 n))
    (if (> n 0)
        n
        (progn
          (when (= (logand *vi-said* 2) 0)
            (setq *vi-said* (logior *vi-said* 2))
            (say 1 "vi: the fields' timing gives no half-line: the VI counts the IPL's 1050"))
          1050))))

;; the half-lines where the fields' active video ends ([DOLPHIN] UpdateParameters)
(defun vi-odd-last ()
  (+ (* 3 (vi-equ)) (vi-prb #x0C) (* 2 (vi-acv)) -1))
(defun vi-even-last ()
  (let* ((odd-end (+ (* 3 (vi-equ)) (vi-prb #x0C) (* 2 (vi-acv))))
         (first (- (+ odd-end (vi-psb #x0C) (* 3 (vi-equ)) (vi-prb #x10)) (- (vi-psb #x0C) (vi-psb #x10)))))
    (+ first (* 2 (vi-acv)) -1)))

(defun vi-update-interrupts ()
  (let ((on 0))
    (declare (type u8 on))
    (dotimes (i 4)
      (let ((hi (vi-reg (+ #x30 (* 4 i)))))
        (when (and (logbitp 15 hi) (logbitp 12 hi)) (setq on 1))))
    (pi-set +int-vi+ on))
  nil)

(defun vi-reset ()
  "the registers as an NTSC console's IPL leaves them ([DOLPHIN] VideoInterface.cpp Preset)"
  (dotimes (i 64) (setf (aref *vi-regs* i) 0))
  (setf (vi-reg #x00) 6                                   ; EQU 6, ACV 0
        (vi-reg #x02) 1                                   ; ENB, NTSC
        (vi-reg #x04) (logior (ash 71 8) 105)             ; HTR0: HCS 71 (bits 24-30), HCE 105 (16-22)
        (vi-reg #x06) 429                                 ; HLW (0-9)
        (vi-reg #x0C) 5 (vi-reg #x0E) 502                 ; VTO: PSB 5, PRB 502
        (vi-reg #x10) 4 (vi-reg #x12) 503                 ; VTE: PSB 4, PRB 503
        (vi-reg #x30) (logior #x1000 263) (vi-reg #x32) 430  ; DI0: IR_MASK, VCT 263, HCT 430
        (vi-reg #x34) (logior #x1000 1) (vi-reg #x36) 1      ; DI1: IR_MASK, VCT 1, HCT 1
        (vi-reg #x48) (logior (ash 40 8) 40)              ; WPL 40, STD 40
        (vi-reg #x6C) 1)                                  ; 54 MHz
  (setq *vi-half-line* 0 *vi-line-start* *now* *vi-said* 0)
  (sched-in ev-vi (vi-ticks-per-half-line))
  (vi-update-interrupts)
  nil)

(defun vi-hlw-eff ()
  "effective HLW: HLW when non-zero, else the IPL's 429"
  (let ((hlw (vi-hlw)))
    (declare (type u32 hlw))
    (if (= hlw 0) 429 hlw)))

(defun vi-half-line-event ()
  "the VI's next half-line ([DOLPHIN] VideoInterfaceManager::Update)"
  (let ((hl *vi-half-line*) (total (vi-total-half-lines)))
    (declare (type u32 hl total))
    (cond ((= hl (vi-odd-last)) (vi-field-done 0))
          ((= hl (vi-even-last)) (vi-field-done 1)))
    (setq hl (+ hl 1))
    (when (>= hl total) (setq hl 0))
    (setq *vi-half-line* hl)
    (when (= (logand hl 1) 0) (setq *vi-line-start* *now*))
    ;; the display interrupts whose line (and half) this is
    ;; UNVERIFIED exact hardware behavior when HLW = 0 (uses effective HLW 429)
    (let ((hlw (vi-hlw-eff)))
      (dotimes (i 4)
        (let* ((off (+ #x30 (* 4 i))) (hi (vi-reg off)) (hct (logand (vi-reg (+ off 2)) #x7FF))
               (vct (logand hi #x7FF)))
          (when (and (= (+ 1 (ash hl -1)) vct) (= (logand hl 1) (if (> hct hlw) 1 0)))
            (setf (vi-reg off) (logior hi #x8000))))))
    (vi-update-interrupts)
    (sched-in ev-vi (vi-ticks-per-half-line)))
  nil)

(defun vi-read16 (off)
  (declare (type u32 off))
  (cond ((= off #x2C) (+ 1 (ash *vi-half-line* -1)))
        ((= off #x2E)
         ;; UNVERIFIED exact hardware behavior when HLW = 0 (uses effective HLW 429)
         (let* ((hlw (vi-hlw-eff))
                (elapsed (if (>= *now* *vi-line-start*) (- *now* *vi-line-start*) 0))
                (v (+ 1 (floor (* hlw elapsed) (vi-ticks-per-half-line)))))
           (declare (type u64 elapsed v))
           (min (max v 1) (* 2 hlw))))
        ((< off #x80) (vi-reg off))
        (t (io-unknown +dev-vi+ off 16 0 0) 0)))

(defun vi-write16 (off v)
  (declare (type u32 off) (type u16 v))
  (cond ((= off #x02)
         ;; RST clears every display interrupt and reads 0 ([DOLPHIN] VI_CONTROL_REGISTER)
         (setf (vi-reg #x02) (logandc2 v 2))
         (when (logbitp 1 v)
           (dotimes (i 8) (setf (vi-reg (+ #x30 (* 2 i))) 0))
           (vi-update-interrupts)))
        ((or (= off #x2C) (= off #x2E)) (io-unknown +dev-vi+ off 16 1 v))
        ((and (>= off #x30) (<= off #x3E))
         (setf (vi-reg off) v)
         (vi-update-interrupts))
        ((< off #x80) (setf (vi-reg off) v))
        (t (io-unknown +dev-vi+ off 16 1 v)))
  nil)

;;; the XFB the VI shows (present.lisp)

(defun vi-xfb-address (bottom)
  "the top (BOTTOM 0) or bottom field's XFB, a physical address"
  (declare (type u8 bottom))
  (let* ((top (vi-reg32 #x1C))
         (r (if (= bottom 1) (vi-reg32 #x24) top))
         (fbb (logand r #xFFFFFF)))
    (if (logbitp 28 r) (ash fbb 5) fbb)))

(defun vi-width () (* 16 (logand (ash (vi-reg #x48) -8) #x7F)))
(defun vi-stride-bytes () (* 32 (logand (vi-reg #x48) #xFF)))
(defun vi-interlaced-p () (and (= (logand (vi-half-lines-even) 1) 1) (not (logbitp 2 (vi-reg #x02)))))
