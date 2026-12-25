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

(defun vi-beam-sample ()
  "the beam's sample on its line, from 1"
  (let* ((hlw (max 1 (vi-hlw)))
         (v (+ 1 (floor (* hlw (- *now* *vi-line-start*)) (vi-ticks-per-half-line)))))
    (declare (type u64 v))
    (min (max v 1) (* 2 hlw))))

;; (no offset wraps: an offset with no register is counted). Below 80h a halfword that has no register here is kept
;; as written.
(defdevice vi :size #x100000000 :aligned t :width 16 :order :be :lanes t
  :rest (if (< off #x80) (vi-reg off) (progn (io-unknown +dev-vi+ off 16 0 0) 0))
  :rest-write ((cond ((>= off #x80) (io-unknown +dev-vi+ off 16 1 v))
               (t (setf (vi-reg off) (logior (logand (vi-reg off) (lognot mask)) (logand v mask)))
                  (when (and (>= off #x30) (<= off #x3E)) (vi-update-interrupts))))))
(defdevreg vi vtr   #x00 :place (vi-reg #x00) :reset 6)
(defdevreg vi dcr   #x02 :place (vi-reg #x02) :reset 1 :keep #xFFFD
  ;; RST clears every display interrupt and reads 0 ([DOLPHIN] VI_CONTROL_REGISTER)
  :write ((when (logbitp 1 written)
            (dotimes (i 8) (setf (vi-reg (+ #x30 (* 2 i))) 0))
            (vi-update-interrupts))))
(defdevreg vi htr0  #x04 :place (vi-reg #x04) :reset (logior (ash 71 8) 105))
(defdevreg vi htr1  #x06 :place (vi-reg #x06) :reset 429)
(defdevreg vi vto-h #x0C :place (vi-reg #x0C) :reset 5)
(defdevreg vi vto-l #x0E :place (vi-reg #x0E) :reset 502)
(defdevreg vi vte-h #x10 :place (vi-reg #x10) :reset 4)
(defdevreg vi vte-l #x12 :place (vi-reg #x12) :reset 503)
(defdevreg vi tfbl-h #x1C :place (vi-reg #x1C))
(defdevreg vi tfbl-l #x1E :place (vi-reg #x1E))
(defdevreg vi bfbl-h #x24 :place (vi-reg #x24))
(defdevreg vi bfbl-l #x26 :place (vi-reg #x26))
(defdevreg vi vct #x2C :access :ro :read (+ 1 (ash *vi-half-line* -1)) :moves t
  :write ((io-unknown +dev-vi+ #x2C 16 1 v)))
(defdevreg vi hct #x2E :access :ro :read (vi-beam-sample) :moves t :write ((io-unknown +dev-vi+ #x2E 16 1 v)))
(defdevreg vi di0-h #x30 :place (vi-reg #x30) :reset (logior #x1000 263) :write ((vi-update-interrupts)))
(defdevreg vi di0-l #x32 :place (vi-reg #x32) :reset 430 :write ((vi-update-interrupts)))
(defdevreg vi di1-h #x34 :place (vi-reg #x34) :reset (logior #x1000 1) :write ((vi-update-interrupts)))
(defdevreg vi di1-l #x36 :place (vi-reg #x36) :reset 1 :write ((vi-update-interrupts)))
(defdevreg vi di2-h #x38 :place (vi-reg #x38) :write ((vi-update-interrupts)))
(defdevreg vi di2-l #x3A :place (vi-reg #x3A) :write ((vi-update-interrupts)))
(defdevreg vi di3-h #x3C :place (vi-reg #x3C) :write ((vi-update-interrupts)))
(defdevreg vi di3-l #x3E :place (vi-reg #x3E) :write ((vi-update-interrupts)))
(defdevreg vi picture #x48 :place (vi-reg #x48) :reset (logior (ash 40 8) 40))  ; WPL, STD
(defdevreg vi clock   #x6C :place (vi-reg #x6C) :reset 1)                      ; 1: 54 MHz
(define-device-access vi :read vi-read16 :write vi-write-masked :parts (vi-part-read vi-part-write))
(defun vi-write16 (off v) (declare (type u32 off) (type u16 v)) (vi-write-masked off v #xFFFF))

(defconstant +vi-sample-54+ (floor (* 2 +cpu-hz+) 54000000))
(defconstant +vi-sample-27+ (floor (* 2 +cpu-hz+) 27000000))

(defun vi-equ () (logand (vi-reg #x00) #xF))
(defun vi-acv () (logand (ash (vi-reg #x00) -4) #x3FF))
(defun vi-hlw () (logand (vi-reg #x06) #x3FF))
(defun vi-prb (off) (declare (type u32 off)) (logand (vi-reg (+ off 2)) #x3FF))
(defun vi-psb (off) (declare (type u32 off)) (logand (vi-reg off) #x3FF))

(defun vi-half-lines-odd () (+ (* 3 (vi-equ)) (vi-prb #x0C) (* 2 (vi-acv)) (vi-psb #x0C)))
(defun vi-half-lines-even () (+ (* 3 (vi-equ)) (vi-prb #x10) (* 2 (vi-acv)) (vi-psb #x10)))

(defun vi-ticks-per-half-line ()
  "core cycles a half-line: HLW samples of 2 * +cpu-hz+ / the VI's clock ([DOLPHIN] GetTicksPerHalfLine);
   a timing with no half-line (HLW 0) takes the IPL's 429, said once"
  (let ((sample (if (= (logand (vi-reg #x6C) 1) 1) +vi-sample-54+ +vi-sample-27+))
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
  (vi-registers-reset)
  (setq *vi-half-line* 0 *vi-line-start* *now* *vi-said* 0)
  (sched-in ev-vi (vi-ticks-per-half-line))
  (vi-update-interrupts)
  nil)

(defun vi-half-line-event ()
  "the VI's next half-line ([DOLPHIN] VideoInterfaceManager::Update)"
  (let* ((hl *vi-half-line*)
         (vtr (vi-reg #x00))
         (equ3 (* 3 (logand vtr #xF)))
         (acv2 (ash (logand (ash vtr -4) #x3FF) 1))
         (psb-o (logand (vi-reg #x0C) #x3FF))
         (prb-o (logand (vi-reg #x0E) #x3FF))
         (psb-e (logand (vi-reg #x10) #x3FF))
         (prb-e (logand (vi-reg #x12) #x3FF))
         (odd-end (+ equ3 prb-o acv2))
         (n (+ odd-end psb-o equ3 prb-e acv2 psb-e))
         (total (if (> n 0)
                    n
                    (progn
                      (when (= (logand *vi-said* 2) 0)
                        (setq *vi-said* (logior *vi-said* 2))
                        (say 1 "vi: the fields' timing gives no half-line: the VI counts the IPL's 1050"))
                      1050)))
         (odd-last (- (the (signed-byte 32) odd-end) 1))
         (even-last (- (the (signed-byte 32) (+ odd-end equ3 prb-e psb-e acv2)) 1)))
    (declare (type u32 hl equ3 acv2 psb-o prb-o psb-e prb-e odd-end n total)
             (type u16 vtr) (type (signed-byte 32) odd-last even-last))
    (cond ((= (the (signed-byte 32) hl) odd-last) (vi-field-done 0))
          ((= (the (signed-byte 32) hl) even-last) (vi-field-done 1)))
    (setq hl (+ hl 1))
    (when (>= hl total) (setq hl 0))
    (setq *vi-half-line* hl)
    (when (= (logand hl 1) 0) (setq *vi-line-start* *now*))
    ;; the display interrupts whose line (and half) this is, and the VI's PI line
    (let ((hlw (logand (vi-reg #x06) #x3FF))
          (line (+ 1 (ash hl -1)))
          (half (logand hl 1))
          (on 0))
      (declare (type u32 hlw line half) (type u8 on))
      (dotimes (i 4)
        (let* ((off (+ #x30 (ash i 2)))
               (hi (vi-reg off))
               (hct (logand (vi-reg (+ off 2)) #x7FF))
               (vct (logand hi #x7FF)))
          (declare (type u32 off) (type u16 hi hct vct))
          (when (and (= line vct) (= half (if (> hct hlw) 1 0)))
            (setq hi (logior hi #x8000))
            (setf (vi-reg off) hi))
          (when (= (logand hi #x9000) #x9000)
            (setq on 1))))
      (pi-set +int-vi+ on)
      (when (= hlw 0)
        (when (= (logand *vi-said* 1) 0)
          (setq *vi-said* (logior *vi-said* 1))
          (say 1 "vi: HLW 0 gives no half-line: the timing takes the IPL's HLW of 429"))
        (setq hlw 429))
      (sched-in ev-vi (* (if (= (logand (vi-reg #x6C) 1) 1) +vi-sample-54+ +vi-sample-27+) hlw))))
  nil)

;;; the XFB the VI shows (present.lisp)

(defun vi-xfb-address (bottom)
  "the top (BOTTOM 0) or bottom field's XFB, a physical address"
  (declare (type u8 bottom))
  (let* ((top (vi-reg32 #x1C))
         (r (if (= bottom 1) (vi-reg32 #x24) top))
         (fbb (logand r #xFFFFFF)))
    (if (logbitp 28 top) (ash fbb 5) fbb)))

(defun vi-width () (* 16 (logand (ash (vi-reg #x48) -8) #x7F)))
(defun vi-stride-bytes () (* 32 (logand (vi-reg #x48) #xFF)))
(defun vi-interlaced-p () (and (= (logand (vi-half-lines-even) 1) 1) (not (logbitp 2 (vi-reg #x02)))))
