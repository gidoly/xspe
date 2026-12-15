;;;; audmix.lisp - the audio state's sources: streams at their own rates, each taken to the output's rate, summed.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine with several sound sources of their own rates (a PC with a
;;;; Sound Blaster: the DSP's PCM at the rate the program set, the OPL3 at
;;;; 49716 Hz; a Gravis Ultrasound at its voices' rate) gives each as a
;;;; source (AUD-SRC): its frames go through its own resampler (AUD-RS-FEED,
;;;; by the rule the host asks for) to the output's rate, into a FIFO of
;;;; output frames. The machine's mixer takes one frame from every source
;;;; for each output frame and sums them, saturated (AUD-SRC-TAKE). A source
;;;; makes its frames as the machine's time passes (each to its own clock,
;;;; AUD-CLOCK-SAMPLE); the mixer makes the output's frames up to the same
;;;; time, so a FIFO holds a few frames at most. A source with no frame yet
;;;; gives its last one again (counted: AUD-SRC-UNDER); a FIFO full drops its
;;;; oldest (AUD-SRC-OVER). Both are said by the machine, not here.

(in-package :core)

(defconstant +aud-src-len+ 1024)

(defstruct (aud-src (:conc-name aud-src-))
  (rs (make-aud-rs) :type aud-rs)
  (l (make-array 1024 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (1024)))
  (r (make-array 1024 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (1024)))
  (head 0 :type u32) (n 0 :type u32)
  (last-l 0 :type s32) (last-r 0 :type s32)
  (made 0 :type u64)                     ; the source's own frames made since its start
  (under 0 :type u32) (over 0 :type u32))

(defun aud-src-set (s in out interp)
  "the source S at IN frames a second into an output at OUT by the rule INTERP, empty"
  (declare (type aud-src s) (type u32 in out) (type u8 interp))
  (aud-rs-set (aud-src-rs s) in out interp)
  (setf (aud-src-head s) 0 (aud-src-n s) 0 (aud-src-last-l s) 0 (aud-src-last-r s) 0 (aud-src-made s) 0)
  nil)

(defun aud-src-rate (s in)
  "the source S's own rate changed to IN (a DSP's new time constant): its resampler from there, its FIFO kept"
  (declare (type aud-src s) (type u32 in))
  (let ((rs (aud-src-rs s)))
    (unless (= (aud-rs-in rs) in)
      (aud-rs-set rs in (aud-rs-out rs) (aud-rs-interp rs))))
  nil)

(defun aud-src-push (s l r)
  "an output frame L R into the source S's FIFO"
  (declare (type aud-src s) (type s32 l r))
  (when (>= (aud-src-n s) +aud-src-len+)
    (setf (aud-src-head s) (logand (+ (aud-src-head s) 1) (- +aud-src-len+ 1))
          (aud-src-n s) (- (aud-src-n s) 1) (aud-src-over s) (+ (aud-src-over s) 1)))
  (let ((i (logand (+ (aud-src-head s) (aud-src-n s)) (- +aud-src-len+ 1))))
    (declare (type u32 i))
    (setf (aref (aud-src-l s) i) l (aref (aud-src-r s) i) r (aud-src-n s) (+ (aud-src-n s) 1)))
  nil)

(defun aud-src-frame (s l r)
  "a frame L R of the source S at its own rate: resampled, its output frames into its FIFO"
  (declare (type aud-src s) (type s32 l r))
  (setf (aud-src-made s) (+ (aud-src-made s) 1))
  (aud-rs-feed ((aud-src-rs s) l r ol or) (aud-src-push s ol or))
  nil)

(defun aud-src-take (s side)
  "the source S's next output frame's SIDE (0 left: the frame is taken then; 1 right: the frame the left was taken
   from). A FIFO empty gives the last frame again"
  (declare (type aud-src s) (type u32 side))
  (if (= side 1)
      (aud-src-last-r s)
      (progn
        (if (= (aud-src-n s) 0)
            (setf (aud-src-under s) (+ (aud-src-under s) 1))
            (let ((i (aud-src-head s)))
              (declare (type u32 i))
              (setf (aud-src-last-l s) (aref (aud-src-l s) i) (aud-src-last-r s) (aref (aud-src-r s) i)
                    (aud-src-head s) (logand (+ i 1) (- +aud-src-len+ 1)) (aud-src-n s) (- (aud-src-n s) 1))))
        (aud-src-last-l s))))
