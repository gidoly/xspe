;;;; isa.lisp - the ISA cards of the Q35 board: the 8237 pair, and the sound cards -device names, on the LPC's ISA side.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ICH9's LPC bridge decodes the legacy ISA side ([ICH9] 5.1): its 8237
;;;; pair (src/dev/bus/isa/dma.lisp, the ports legacy.lisp gave no transfer to
;;;; before) and the cards a run names with QEMU's -device (main.lisp), each
;;;; at the base, IRQ and DMA channels its properties choose:
;;;;
;;;;   -device sb16,iobase=0x220,irq=5,dma=1,dma16=5,mpu=0x330
;;;;                 a Sound Blaster 16 (src/dev/audio/sb16); sbpro2, sbpro, sb2,
;;;;                 sb1 the older models (no dma16, no MPU), at most one
;;;;   -device gus,iobase=0x240,irq=11,dma=1,ram=1024
;;;;                 a Gravis UltraSound (src/dev/audio/gus), its DRAM in KiB
;;;;   -device adlib,iobase=0x388
;;;;                 an AdLib: a YM3812 at 388h-389h (QEMU's adlib defaults to
;;;;                 220h; the real card's base is 388h). Without one, a
;;;;                 Sound Blaster answers 388h-38Bh with its FM
;;;;
;;;; The cards decode their own ports inside the ranges this file declares
;;;; (200h-2FFh, 300h-37Fh, 388h-38Bh): a port no card takes reads FFh. Each
;;;; access first brings the card to the machine's time (*TICKS*, +CPU-HZ+);
;;;; after it, the card's IRQ line goes to the 8259s (q35-isa-irq). Its next
;;;; IRQ is an event of the board (define-q35-timer: snd-next), so a halted
;;;; CPU wakes for it.
;;;;
;;;; The output: at each slice the cards' samples up to the machine's time
;;;; are made, then the output's frames up to it (src/lib/audout.lisp: the
;;;; ring at the host's rate), each the sum of the cards' frames at that rate
;;;; (src/core/audio/audmix.lisp), saturated. With no card the output is not opened.

(in-package :sys.q35)

(declaim (type u32 *opt-sb16* *opt-sbpro2* *opt-sbpro* *opt-sb2* *opt-sb1* *opt-sb-iobase* *opt-sb-irq* *opt-sb-dma*
               *opt-sb-dma16* *opt-sb-mpu* *opt-adlib* *opt-adlib-iobase* *opt-gus* *opt-gus-iobase* *opt-gus-irq*
               *opt-gus-dma* *opt-gus-ram* *snd-cards* *snd-rate* *snd-lines*)
         (type u64 *snd-out*) (type isadma *isadma*) (type sb *sb*) (type opl *adlib*) (type gus *gus*))
(defparameter *opt-sb16* 0)
(defparameter *opt-sbpro2* 0)
(defparameter *opt-sbpro* 0)
(defparameter *opt-sb2* 0)
(defparameter *opt-sb1* 0)
(defparameter *opt-sb-iobase* #x220)
(defparameter *opt-sb-irq* 5)
(defparameter *opt-sb-dma* 1)
(defparameter *opt-sb-dma16* 5)
(defparameter *opt-sb-mpu* #x330)
(defparameter *opt-adlib* 0)
(defparameter *opt-adlib-iobase* #x388)
(defparameter *opt-gus* 0)
(defparameter *opt-gus-iobase* #x240)
(defparameter *opt-gus-irq* 11)
(defparameter *opt-gus-dma* 1)
(defparameter *opt-gus-ram* 1024)

(defparameter *isadma* (make-isadma))
(defparameter *sb* (make-sb))
(defparameter *adlib* (make-opl))
(defparameter *gus* (make-gus))
(defparameter *snd-cards* 0)       ; 1: a card is there, the output is open (or there is none)
(defparameter *snd-rate* 48000)    ; the output's rate
(defparameter *snd-out* 0)         ; the output's frames made
(defparameter *snd-lines* 0)       ; the cards' IRQ lines as the 8259s last saw them, a bit an IRQ

;;; ---- the 8237 pair ---------------------------------------------------------------------------------------

(define-q35-ports dma (#x00 #x1F) (#x81 #x8F) (#xC0 #xDF))
(define-q35-reset dma)
(defun dma-reset () (isadma-reset *isadma*) nil)
(defun dma-port-read (port size) (declare (type u32 port size) (ignorable size)) (isadma-port-read *isadma* port))
(defun dma-port-write (port size v)
  (declare (type u32 port size v) (ignorable size))
  (isadma-port-write *isadma* port v)
  nil)

;;; ---- the sound cards ---------------------------------------------------------------------------------------

(defun sb-version-opt ()
  "the Sound Blaster model -device named (the newest when several), 0 for none"
  (cond ((= *opt-sb16* 1) +sb-16+) ((= *opt-sbpro2* 1) +sb-pro2+) ((= *opt-sbpro* 1) +sb-pro+)
        ((= *opt-sb2* 1) +sb-v2+) ((= *opt-sb1* 1) +sb-v1+) (t 0)))

(define-q35-ports snd (#x200 #x2FF) (#x300 #x37F) (#x388 #x38B))
(define-q35-reset snd)
(define-q35-timer snd)

(defun snd-rule ()
  "the cards' resampling rule: the host's, else HOLD (the audio state's default)"
  (aout-rule (aud-code aud-interp hold)))

(defun snd-reset ()
  "the cards at power-on and at each reset: the output opened once, at the first"
  (let ((v (sb-version-opt)))
    (declare (type u32 v))
    (when (and (= *snd-cards* 0) (or (> v 0) (= *opt-adlib* 1) (= *opt-gus* 1)))
      (setq *snd-cards* 1)
      (when (= (aout-start 0) 1) (setq *snd-rate* (aout-rate))))
    (setq *snd-out* (aud-clock-sample *ticks* +cpu-hz+ *snd-rate*))
    (when (> v 0)
      (sb-reset *sb* v +cpu-hz+ *snd-rate* (snd-rule))
      (let ((c (sb-card *sb*)))
        (setf (isa-card-present c) 1 (isa-card-iobase c) *opt-sb-iobase* (isa-card-irq c) *opt-sb-irq*
              (isa-card-dma c) *opt-sb-dma* (isa-card-dma16 c) (if (= v +sb-16+) *opt-sb-dma16* *opt-sb-dma*))
      (say 2 "q35: Sound Blaster (DSP model " (udec v) ") at " (hex *opt-sb-iobase* 3) "h, IRQ " (udec *opt-sb-irq*)
           ", DMA " (udec *opt-sb-dma*) ", 16-bit DMA " (udec (isa-card-dma16 c)))))
    (when (= *opt-adlib* 1)
      (opl-reset *adlib* 2 *snd-rate* (snd-rule)))
    ;; one OPL on the host's real chip, if it has one (docs/audio.md, "A real OPL"): the AdLib's, else the
    ;; Sound Blaster's
    (when (= (if (= *opt-adlib* 1) (opl-use-host *adlib*) (if (> v 0) (opl-use-host (sb-opl *sb*)) 0)) 1)
      (say 2 "q35: the OPL's writes go to the host's real chip"))
    (when (= *opt-gus* 1)
      (gus-reset *gus* +cpu-hz+ *snd-rate* (snd-rule) (* 1024 *opt-gus-ram*))
      (let ((c (gus-card *gus*)))
        (setf (isa-card-present c) 1 (isa-card-iobase c) *opt-gus-iobase* (isa-card-irq c) *opt-gus-irq*
              (isa-card-dma c) *opt-gus-dma*))))
  (snd-lines)
  nil)

(defun snd-adlib-p (port)
  (declare (type u32 port))
  (and (= *opt-adlib* 1) (>= port *opt-adlib-iobase*) (<= port (+ *opt-adlib-iobase* 1))))

(defun snd-lines ()
  "the cards' IRQ lines to the 8259s, each IRQ the OR of the cards on it (IRQ 2 is the slave's 9), when one changed"
  (let ((l 0))
    (declare (type u32 l))
    (when (and (> (sb-version-opt) 0) (= (sb-line *sb*) 1))
      (setq l (logior l (ash 1 (isa-card-irq (sb-card *sb*))))))
    (when (and (= *opt-gus* 1) (= (gus-line *gus*) 1))
      (setq l (logior l (ash 1 (isa-card-irq (gus-card *gus*))))))
    (when (logbitp 2 l) (setq l (logior (logand l (lognot 4)) #x200)))
    (unless (= l *snd-lines*)
      (dotimes (k 16)
        (unless (= (ldb (byte 1 k) l) (ldb (byte 1 k) *snd-lines*)) (q35-isa-irq k (ldb (byte 1 k) l))))
      (setq *snd-lines* l)))
  nil)

(defun snd-byte-read (port)
  (declare (type u32 port))
  (cond ((and (= *opt-gus* 1) (= (gus-port-p *gus* port) 1)) (gus-read *gus* port *ticks*))
        ((and (> (sb-version-opt) 0) (= (sb-port-p *sb* port) 1)) (sb-read *sb* *isadma* port *ticks*))
        ((and (> (sb-version-opt) 0) (= (sb-mpu-p *sb* port *opt-sb-mpu*) 1))
         (sb-catch-up *sb* *isadma* *ticks*)
         (sb-mpu-read *sb* (- port *opt-sb-mpu*)))
        ((snd-adlib-p port)
         (opl-catch-up *adlib* (aud-clock-sample *ticks* +cpu-hz+ +opl-rate+))
         (opl-read *adlib* (- port *opt-adlib-iobase*)))
        ((and (> (sb-version-opt) 0) (>= port #x388) (<= port #x38B))
         (sb-catch-up *sb* *isadma* *ticks*)
         (opl-read (sb-opl *sb*) (- port #x388)))
        (t #xFF)))

(defun snd-byte-write (port v)
  (declare (type u32 port v))
  (cond ((and (= *opt-gus* 1) (= (gus-port-p *gus* port) 1)) (gus-write *gus* *isadma* port v *ticks*))
        ((and (> (sb-version-opt) 0) (= (sb-port-p *sb* port) 1)) (sb-write *sb* *isadma* port v *ticks*))
        ((and (> (sb-version-opt) 0) (= (sb-mpu-p *sb* port *opt-sb-mpu*) 1))
         (sb-catch-up *sb* *isadma* *ticks*)
         (sb-mpu-write *sb* (- port *opt-sb-mpu*) v))
        ((snd-adlib-p port)
         (opl-catch-up *adlib* (aud-clock-sample *ticks* +cpu-hz+ +opl-rate+))
         (opl-write *adlib* (- port *opt-adlib-iobase*) v))
        ((and (> (sb-version-opt) 0) (>= port #x388) (<= port #x38B))
         (sb-catch-up *sb* *isadma* *ticks*)
         (opl-write (sb-opl *sb*) (- port #x388) v))
        (t nil))
  nil)

(defun snd-port-read (port size)
  "an 8-bit card answers a wider access byte by byte"
  (declare (type u32 port size))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (k size) (setq v (logior v (ash (snd-byte-read (+ port k)) (* 8 k)))))
    (snd-lines)
    v))

(defun snd-port-write (port size v)
  (declare (type u32 port size v))
  (dotimes (k size) (snd-byte-write (+ port k) (ldb (byte 8 (* 8 k)) v)))
  (snd-lines)
  nil)

(defun snd-sync ()
  "the cards brought to *TICKS*, then the output's frames up to it"
  (when (= *snd-cards* 1)
    (let ((v (sb-version-opt)))
      (declare (type u32 v))
      (when (> v 0) (sb-catch-up *sb* *isadma* *ticks*))
      (when (= *opt-adlib* 1) (opl-catch-up *adlib* (aud-clock-sample *ticks* +cpu-hz+ +opl-rate+)))
      (when (= *opt-gus* 1) (gus-catch-up *gus* *ticks*))
      (let ((due (aud-clock-sample *ticks* +cpu-hz+ *snd-rate*)))
        (declare (type u64 due))
        (loop while (< *snd-out* due) do
          (let ((l 0) (r 0))
            (declare (type s32 l r))
            (when (> v 0) (setq l (sb-take *sb* 0) r (sb-take *sb* 1)))
            (when (= *opt-adlib* 1)
              (setq l (+ l (aud-src-take (opl-src *adlib*) 0)) r (+ r (aud-src-take (opl-src *adlib*) 1))))
            (when (= *opt-gus* 1) (setq l (+ l (gus-take *gus* 0)) r (+ r (gus-take *gus* 1))))
            (aout-frame (aud-sat16 l) (aud-sat16 r)))
          (setq *snd-out* (+ *snd-out* 1))))
      (snd-lines)))
  nil)

(defun snd-next ()
  "the CPU ticks to the cards' next IRQ"
  (min (if (> (sb-version-opt) 0) (sb-next *sb* *ticks*) #xFFFFFFFFFFFFFFFF)
       (if (= *opt-gus* 1) (gus-next *gus* *ticks*) #xFFFFFFFFFFFFFFFF)))
