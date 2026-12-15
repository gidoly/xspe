;;;; opl.lisp - the YM3812 (OPL2) and the YMF262 (OPL3): address and data ports, timers, status, over the FM voices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The chip's own part ([YM3812], [YMF262], [86BOX] snd_opl3_nuked.c for
;;;; what a program sees): the voices are the audio state's
;;;; (src/core/audio/audfm.lisp), written through AUD-FM-WRITE. Here:
;;;;
;;;;   the ports   0 the address (write) and the status (read), 1 the data;
;;;;               an OPL3's 2 is the second bank's address (an address of
;;;;               105h always, any other only with NEW set), 3 its data. An
;;;;               OPL2 decodes A0 only. A status read at 1-3 gives FFh.
;;;;   01h         an OPL2's WSE (bit 5): with it clear, every operator plays
;;;;               waveform 0 whatever E0h-F5h hold (the OPL3 has no WSE)
;;;;   02h, 03h    the timers' start values: timer 1 counts every 4 samples
;;;;               (80 us), timer 2 every 16 (320 us); a count passing FFh
;;;;               sets its flag (status bit 6, 5) unless masked (04h bit 6,
;;;;               5), and starts again from the start value
;;;;   04h         bit 7 clears the flags (the rest of the write ignored);
;;;;               else bits 0, 1 start (the start value loaded, also for a
;;;;               timer that runs already, as [86BOX] does) or stop each
;;;;               timer, a stopped timer's flag cleared
;;;;   status      bit 7 set while a flag is, bits 6, 5 the flags; an OPL2's
;;;;               bits 2:1 read as 1 (06h: how a program tells an OPL2 from
;;;;               an OPL3, [86BOX])
;;;;
;;;; Time: the chip makes a sample each 288 cycles of its 14.31818 MHz clock
;;;; (+OPL-RATE+, 49716 Hz). OPL-CATCH-UP makes the samples up to the
;;;; machine's time before each access, so a write takes effect between
;;;; samples as on the chip; each sample's outputs A and B (an OPL2's one
;;;; output on both sides) go into the chip's source (OPL-SRC), which the
;;;; machine mixes.
;;;;
;;;; A host that drives a real OPL (OPL-USE-HOST: the machine chooses the
;;;; one OPL it plays) gets each register write as it is made, with the
;;;; output's frame then (HOST-FM-WRITE, AOUT-POS; the DOS resolute's
;;;; oplhost.c); the chip's samples are then silence here, its timers and
;;;; status still this chip's. A ring keeps the last 256 writes with their
;;;; sample too (OPL-TAKE-WRITE), for a host that takes them itself.
;;;;
;;;; Not described: the YM3812's own rules where they differ from the
;;;; YMF262's in its OPL2 mode ([NUKED-OPL2]: its envelope mute, its channels'
;;;; parameters taken a sample late, its rhythm's doubled outputs, the
;;;; YM3014's floating-point DAC). An OPL2 plays by the YMF262's rules, said
;;;; once (OPL-REFUSE). The CSM mode (08h bit 7) is refused by name.

(in-package :dev.audio.opl)

(defconstant +opl-rate+ 49716)
(defconstant +rf-ym3812+ 0)
(defconstant +rf-csm+ 1)

(defstruct (opl (:conc-name opl-))
  (fm (make-aud-fm) :type aud-fm)
  (src (make-aud-src) :type aud-src)
  (model 3 :type u8)                    ; 2 the YM3812, 3 the YMF262
  (addr 0 :type u32)                    ; the latched register, bit 8 the second bank
  (wse 0 :type u8)
  (wf (make-array 18 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (18)))
  (start (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (count (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (ctl 0 :type u32)
  (flags 0 :type u32)                   ; status bits 6, 5
  (made 0 :type u64)                    ; samples made since the reset
  (wreg (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (256)))
  (wat (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (256)))
  (whead 0 :type u32) (wn 0 :type u32)
  (real 0 :type u8)                     ; 1: a host's real OPL plays the writes (OPL-USE-HOST)
  (refused 0 :type u32))

(defun opl-refuse (o bit)
  (declare (type opl o) (type u32 bit))
  (unless (logbitp bit (opl-refused o))
    (setf (opl-refused o) (logior (opl-refused o) (ash 1 bit)))
    (case bit
      (0 (say 1 "opl: the YM3812 plays by the YMF262's rules in its OPL2 mode (its own envelope mute, late channel parameters and DAC are not described)"))
      (t (say 0 "opl: the CSM mode (08h bit 7) is not described: refused"))))
  nil)

(defun opl-reset (o model out interp)
  "the chip of MODEL (2 or 3) at power-on, its source into an output at OUT Hz by the rule INTERP"
  (declare (type opl o) (type u32 model out) (type u8 interp))
  (aud-fm-reset (opl-fm o))
  (aud-src-set (opl-src o) +opl-rate+ out interp)
  (setf (opl-model o) model (opl-addr o) 0 (opl-wse o) 0 (opl-ctl o) 0 (opl-flags o) 0 (opl-made o) 0
        (opl-whead o) 0 (opl-wn o) 0 (opl-real o) 0)
  (dotimes (k 18) (setf (aref (opl-wf o) k) 0))
  (dotimes (k 2) (setf (aref (opl-start o) k) 0 (aref (opl-count o) k) 0))
  nil)

(defun opl-use-host (o)
  "the host's real OPL plays this chip's writes from now, if it has one (after OPL-RESET): -> 1, else 0"
  (declare (type opl o))
  (setf (opl-real o) (if (= (host-synth-open (opl-model o)) 1) 1 0))
  (when (= (opl-real o) 1) (syn-release))         ; (a synth build's solver gives the chip up)
  (opl-real o))

(defun timer-tick (o k)
  "timer K's count a step: past FFh its flag, unless masked, and its start value again"
  (declare (type opl o) (type u32 k))
  (let ((c (logand (+ (aref (opl-count o) k) 1) #xFF)))
    (declare (type u32 c))
    (if (= c 0)
        (progn
          (unless (logbitp (- 6 k) (opl-ctl o)) (setf (opl-flags o) (logior (opl-flags o) (ash 1 (- 6 k)))))
          (setf (aref (opl-count o) k) (aref (opl-start o) k)))
        (setf (aref (opl-count o) k) c)))
  nil)

(defun opl-catch-up (o upto)
  "the chip's samples made up to its sample UPTO (the machine's time at +OPL-RATE+)"
  (declare (type opl o) (type u64 upto))
  (let ((fm (opl-fm o)) (n (if (= (opl-model o) 3) 36 18)))
    (declare (type aud-fm fm) (type u32 n))
    (loop while (< (opl-made o) upto) do
      (let ((m (opl-made o)))
        (declare (type u64 m))
        (when (and (logbitp 0 (opl-ctl o)) (= (logand m 3) 3)) (timer-tick o 0))
        (when (and (logbitp 1 (opl-ctl o)) (= (logand m 15) 15)) (timer-tick o 1))
        (cond ((= (opl-real o) 1) (aud-src-frame (opl-src o) 0 0))
              (t (aud-fm-sample fm n)
                 (if (= (opl-model o) 3)
                     (aud-src-frame (opl-src o) (aref (aud-fm-outs fm) 0) (aref (aud-fm-outs fm) 1))
                     (aud-src-frame (opl-src o) (aref (aud-fm-outs fm) 0) (aref (aud-fm-outs fm) 0)))))
        (setf (opl-made o) (+ m 1)))))
  nil)

(defun opl-status (o)
  "the status register"
  (declare (type opl o))
  (logior (if (= (opl-flags o) 0) 0 #x80) (opl-flags o) (if (= (opl-model o) 2) #x06 0)))

(defun opl-read (o port)
  "a read of the chip's port PORT (0-3)"
  (declare (type opl o) (type u32 port))
  (if (= (logand port (if (= (opl-model o) 3) 3 1)) 0) (opl-status o) #xFF))

(defun keep-write (o reg v)
  (declare (type opl o) (type u32 reg v))
  ;; (the timers' registers 2-4 stay this chip's: the real one's status is not read)
  (when (and (= (opl-real o) 1) (or (< reg 2) (> reg 4))) (host-synth-write reg v (aout-pos)))
  (let ((i (logand (+ (opl-whead o) (opl-wn o)) 255)))
    (declare (type u32 i))
    (setf (aref (opl-wreg o) i) (logior (ash reg 8) v) (aref (opl-wat o) i) (opl-made o))
    (if (< (opl-wn o) 256)
        (setf (opl-wn o) (+ (opl-wn o) 1))
        (setf (opl-whead o) (logand (+ (opl-whead o) 1) 255))))
  nil)

(defun opl-writes (o) "the register writes kept, not taken yet" (declare (type opl o)) (opl-wn o))
(defun opl-take-write (o)
  "the oldest kept register write: the register << 8 | the value (its sample is OPL-MADE's then)"
  (declare (type opl o))
  (let ((i (opl-whead o)))
    (declare (type u32 i))
    (setf (opl-whead o) (logand (+ i 1) 255) (opl-wn o) (- (opl-wn o) 1))
    (aref (opl-wreg o) i)))

(defun wave-write (o s)
  "operator S's waveform register (an OPL2's, with WSE) into the voices"
  (declare (type opl o) (type u32 s))
  (let* ((r (+ #xE0 (* 8 (floor s 6)) (mod s 6)))
         (v (if (= (opl-wse o) 1) (aref (opl-wf o) s) 0)))
    (declare (type u32 r v))
    (aud-fm-write (opl-fm o) r v))
  nil)

(defun opl-write (o port v)
  "a write of V to the chip's port PORT (0-3)"
  (declare (type opl o) (type u32 port v))
  (let ((p (logand port (if (= (opl-model o) 3) 3 1))) (b (logand v #xFF)))
    (declare (type u32 p b))
    (cond
      ((= p 0) (setf (opl-addr o) b))
      ((= p 2) (setf (opl-addr o) (if (or (= b 5) (= (aud-fm-newm (opl-fm o)) 1)) (logior b #x100) b)))
      (t
       (let ((reg (opl-addr o)))
         (declare (type u32 reg))
         (keep-write o reg b)
         (cond
           ((= reg 2) (setf (aref (opl-start o) 0) b))
           ((= reg 3) (setf (aref (opl-start o) 1) b))
           ((= reg 4)
            (if (logbitp 7 b)
                (setf (opl-flags o) 0)
                (progn
                  (dotimes (k 2)
                    (if (logbitp k b)
                        (setf (aref (opl-count o) k) (aref (opl-start o) k))
                        (setf (opl-flags o) (logand (opl-flags o) (lognot (ash 1 (- 6 k)))))))
                  (setf (opl-ctl o) b))))
           ((and (= reg 8) (logbitp 7 b)) (opl-refuse o +rf-csm+) (aud-fm-write (opl-fm o) reg b))
           ((= (opl-model o) 2)
            (opl-refuse o +rf-ym3812+)
            (cond ((= reg 1)
                   (setf (opl-wse o) (ldb (byte 1 5) b))
                   (dotimes (s 18) (wave-write o s)))
                  ((and (>= reg #xE0) (<= reg #xF5) (/= (aud-fm-reg-slot reg) 255))
                   (setf (aref (opl-wf o) (aud-fm-reg-slot reg)) (logand b 3))
                   (wave-write o (aud-fm-reg-slot reg)))
                  (t (aud-fm-write (opl-fm o) reg b))))
           (t (aud-fm-write (opl-fm o) reg b)))))))
  nil)
