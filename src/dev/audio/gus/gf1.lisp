;;;; gf1.lisp - the Gravis UltraSound (GF1): its ports, voice and global registers, DRAM, DMA, timers and IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The classic GUS ([GUS-SDK] revision 2.22: ULTRAWRD.DOC, GF1HWARE.H; what
;;;; a program sees otherwise as [86BOX] snd_gus.c has it): a GF1 of 32 voices over up to
;;;; 1 MiB of DRAM, its voices core/audio/audwt.lisp's bank (the GF1's 20.9
;;;; addresses its positions times 2^7, its 12-bit log volume the bank's
;;;; +WT-LOG12+ scale, its 16-bit addressing the bank's GF1-16 mode). Its
;;;; ports from the base 2x0h:
;;;;
;;;;   2x0h  the mix control (bit 6 selects what 2xBh writes: IRQ or DMA)
;;;;   2x6h  the IRQ status: bit 2/3 timer 1/2, 5 a voice's wave, 6 a voice's
;;;;         volume ramp, 7 the DMA's terminal count (when 41h bit 5 asks)
;;;;   2x8h  the AdLib-like timer status (read), its index (write); 2x9h data
;;;;   2xBh  the IRQ or the DMA channel latch: the card moves to it
;;;;   3x0h 3x1h  the MIDI UART's status and data: out only, counted
;;;;   3x2h  the voice a voice register reaches; 3x3h the register (00h-0Eh
;;;;         written, 80h-8Fh read; 41h-4Ch the global ones)
;;;;   3x4h 3x5h  the register's low and high byte (an 8-bit one at 3x5h)
;;;;   3x7h  the DRAM byte at 43h/44h's address
;;;;
;;;; The voice registers: 00h its control (bit 0/1 stopped/stop, 2 16-bit, 3
;;;; loop, 4 bidirectional, 5 IRQ at the end, 6 backward, 7 its IRQ pending),
;;;; 01h the frequency control (bits 15:1, 6.9: the step a frame), 02h-05h the
;;;; start and end (20.4), 06h the ramp's rate (bits 5:0 the increment of the
;;;; 12-bit volume, bits 7:6 every 1, 8, 64, 512 frames), 07h 08h the ramp's
;;;; start and end (the volume's top 8 bits), 09h the volume (bits 15:4),
;;;; 0Ah 0Bh the position (20.9), 0Ch the pan (0 left, 15 right: the equal
;;;; power law AUD-PAN-GAIN at 128 x p / 15, floored *unverified*), 0Dh the
;;;; ramp's control (as 00h; bit 2 the rollover: refused once), 0Eh the
;;;; voices that run (14-32: the output rate is 617400 / N Hz floored, 44100
;;;; at 14, [86BOX]'s gusfreqs), 8Fh the IRQ source (the lowest voice with an
;;;; IRQ: bit 7 clear its wave's, bit 6 clear its ramp's, bit 5 always set
;;;; ([GUS-SDK] 2.6.2: 60h|v, A0h|v, 20h|v both, E0h none); the read clears it).
;;;; The ramp's increment is added to the 12-bit volume every 1, 8, 64, 512
;;;; frames ([GUS-SDK] 2.22); the hardware's overshoot past a limit with a
;;;; large step (which the SDK avoids by its 64-4032 limits) is not described:
;;;; the ramp stops at its end.
;;;; The global ones: 41h the DMA's control (bit 0 go, 1 DRAM to the host, 2
;;;; the 16-bit channel's addressing, 5 its IRQ, 6 read: the IRQ pending, 7
;;;; the sample's sign bit flipped), 42h its DRAM address / 16, 43h 44h the
;;;; DRAM's peek address, 45h the timers' IRQ enables (bits 2, 3), 46h 47h
;;;; timer 1 (80 us a count) and 2 (320 us) from their value to 100h, 4Ch the
;;;; reset (bit 0 run, 1 the DAC, 2 the IRQs).
;;;;
;;;; Between two samples by [86BOX]'s rule: linear by the 9-bit fraction when
;;;; the step is below one sample, else the sample at the position (the
;;;; bank's interp 2). A DMA transfer runs at once when 41h starts it, as in
;;;; [86BOX] (the GF1's DMA rate, 41h bits 4:3, is kept, not timed).

(in-package :dev.audio.gus)

(defmacro garr (type n init) `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (gus (:conc-name gus-))
  (card (make-isa-card) :type isa-card)
  (wt (make-aud-wt :gf1-16 1 :interp 2) :type aud-wt)
  (src (make-aud-src) :type aud-src)
  (ram-size #x100000 :type u32)
  (voice 0 :type u32) (global 0 :type u32) (mixctl 0 :type u32) (adidx 0 :type u32) (ad-status 0 :type u32)
  (rst 0 :type u32) (dmactrl 0 :type u32) (dmaaddr 0 :type u32) (peek 0 :type u32) (tctrl 0 :type u32)
  (t1 0 :type u32) (t1l 0 :type u32) (t1on 0 :type u32) (t2 0 :type u32) (t2l 0 :type u32) (t2on 0 :type u32)
  (irqstatus 0 :type u32) (dmaover 0 :type u32)
  (raw (garr u32 512 0) :type (simple-array u32 (512)))    ; voice x 16 + register: the values written
  (pan (garr u8 32 7) :type (simple-array u8 (32)))
  (rate 44100 :type u32) (voices 14 :type u32)
  (hz 1 :type u64) (fbase 0 :type u64) (fdone 0 :type u64) (tbase 0 :type u64) (t80 0 :type u64) (t320 0 :type u64)
  (midi 0 :type u64)
  (refused 0 :type u64))

(defun gus-refuse (g bit)
  (declare (type gus g) (type u32 bit))
  (unless (logbitp bit (gus-refused g))
    (setf (gus-refused g) (logior (gus-refused g) (ash 1 bit)))
    (case bit
      (0 (say 0 "gus: a voice's rollover (0Dh bit 2) is not described: the voice stops at its end"))
      (1 (say 1 "gus: MIDI out has no synthesizer yet: its bytes are counted"))
      (2 (say 0 "gus: a DMA transfer from DRAM to the host (41h bit 1) is not described: refused"))
      (t (say 0 "gus: the GF1's sampling (48h, 49h) is not described: there is no input"))))
  nil)

;;; ---- voices -------------------------------------------------------------------------------------------------

(defun v-addr (hi lo)
  "a 20.x address of two registers as the bank's position: HI bits 12:0 the address's 19:7, LO bits 15:9 its 6:0,
   LO bits 8:0 the 9-bit fraction"
  (declare (type u32 hi lo))
  (ash (logior (ash (logior (ash (logand hi #x1FFF) 7) (ash lo -9)) 9) (logand lo #x1FF)) 7))

(defun v-set-pan (g v)
  (declare (type gus g) (type u32 v))
  (let ((p (floor (* 128 (aref (gus-pan g) v)) 15)) (w (gus-wt g)))
    (declare (type u32 p))
    (setf (aref (aud-wt-gl w) v) (aud-pan-gain p 0) (aref (aud-wt-gr w) v) (aud-pan-gain p 1)))
  nil)

(defun v-ctrl-mode (c)
  "the bank's mode bits of the voice control C (00h)"
  (declare (type u32 c))
  (logior (if (= (logand c 3) 0) +wt-on+ 0) (if (logbitp 2 c) +wt-16bit+ 0) (if (logbitp 3 c) +wt-loop+ 0)
          (if (logbitp 4 c) +wt-bidi+ 0) (if (logbitp 5 c) +wt-irq+ 0) (if (logbitp 6 c) +wt-back+ 0)))

(defun v-rctrl-mode (c)
  (declare (type u32 c))
  (logior (if (= (logand c 3) 0) +wtr-on+ 0) (if (logbitp 3 c) +wtr-loop+ 0) (if (logbitp 4 c) +wtr-bidi+ 0)
          (if (logbitp 5 c) +wtr-irq+ 0) (if (logbitp 6 c) +wtr-back+ 0)))

(defun v-write (g reg val)
  "voice register REG (0-15) of the selected voice, its new 16-bit value VAL"
  (declare (type gus g) (type u32 reg val))
  (let* ((v (logand (gus-voice g) 31)) (w (gus-wt g)) (r (gus-raw g)) (b (* v 16)))
    (declare (type u32 v b))
    (setf (aref r (+ b reg)) val)
    (case reg
      (0 (setf (aref (aud-wt-mode w) v) (v-ctrl-mode val))
         (unless (logbitp 5 val) (setf (aud-wt-irq-wave w) (logand (aud-wt-irq-wave w) (lognot (ash 1 v))))))
      (1 (setf (aref (aud-wt-step w) v) (ash (ash val -1) 7)))
      ((2 3) (setf (aref (aud-wt-start w) v) (v-addr (aref r (+ b 2)) (logand (aref r (+ b 3)) #xFFE0))))
      ((4 5) (setf (aref (aud-wt-end w) v) (v-addr (aref r (+ b 4)) (logand (aref r (+ b 5)) #xFFE0))))
      (6 (setf (aref (aud-wt-vinc w) v) (logand val 63) (aref (aud-wt-vperiod w) v) (ash 1 (* 3 (ash (logand val #xFF) -6)))))
      (7 (setf (aref (aud-wt-vstart w) v) (ash (logand val #xFF) 4)))
      (8 (setf (aref (aud-wt-vend w) v) (ash (logand val #xFF) 4)))
      (9 (setf (aref (aud-wt-vol w) v) (ash val -4)))
      ((10 11) (setf (aref (aud-wt-pos w) v) (v-addr (aref r (+ b 10)) (aref r (+ b 11)))))
      (12 (setf (aref (gus-pan g) v) (logand val 15)) (v-set-pan g v))
      (13 (setf (aref (aud-wt-vmode w) v) (v-rctrl-mode val))
          (when (logbitp 2 val) (gus-refuse g 0))
          (unless (logbitp 5 val) (setf (aud-wt-irq-vol w) (logand (aud-wt-irq-vol w) (lognot (ash 1 v))))))
      (14 (let ((n (max 14 (min 32 (+ (logand val 63) 1)))))
            (declare (type u32 n))
            (setf (gus-voices g) n (aud-wt-voices w) n)
            (gus-set-rate g (floor 617400 n))))
      (t nil)))
  nil)

(defun irq-source (g)
  "the 8Fh value: the lowest voice with a wave or ramp IRQ, bit 7 clear for its wave's, bit 6 for its ramp's
   ([GUS-SDK] 2.6.2; [86BOX] sets bit 7 when both are pending), E0h for none"
  (declare (type gus g))
  (let ((w (gus-wt g)))
    (dotimes (c 32 #xE0)
      (let ((wv (ldb (byte 1 c) (aud-wt-irq-wave w))) (rv (ldb (byte 1 c) (aud-wt-irq-vol w))))
        (declare (type u32 wv rv))
        (when (or (= wv 1) (= rv 1))
          (return (logior #x20 c (if (= wv 1) 0 #x80) (if (= rv 1) 0 #x40))))))))

(defun v-read (g reg)
  "voice register REG (0-15) of the selected voice, as 16 bits"
  (declare (type gus g) (type u32 reg))
  (let* ((v (logand (gus-voice g) 31)) (w (gus-wt g)) (r (gus-raw g)) (b (* v 16)))
    (declare (type u32 v b))
    (case reg
      (0 (let ((m (aref (aud-wt-mode w) v)))
           (declare (type u32 m))
           (logior (logand (aref r b) #x7C) (if (= (logand m +wt-on+) 0) 1 0) (if (= (logand m +wt-back+) 0) 0 #x40)
                   (if (logbitp v (aud-wt-irq-wave w)) #x80 0))))
      (9 (ash (aref (aud-wt-vol w) v) 4))
      (10 (logand (ash (aref (aud-wt-pos w) v) (- (+ 7 9 7))) #x1FFF))
      (11 (let ((a (ash (aref (aud-wt-pos w) v) -7)))
            (declare (type u64 a))
            (logior (ash (logand (ash a -9) #x7F) 9) (logand a #x1FF))))
      (13 (let ((m (aref (aud-wt-vmode w) v)))
            (declare (type u32 m))
            (logior (logand (aref r (+ b 13)) #x3C) (if (= (logand m +wtr-on+) 0) 1 0)
                    (if (= (logand m +wtr-back+) 0) 0 #x40) (if (logbitp v (aud-wt-irq-vol w)) #x80 0))))
      (14 (logior #xC0 (- (gus-voices g) 1)))
      (15 (let ((s (irq-source g)))
            (declare (type u32 s))
            (unless (= s #xE0)
              (let ((c (logand s 31)))
                (setf (aud-wt-irq-wave w) (logand (aud-wt-irq-wave w) (lognot (ash 1 c)))
                      (aud-wt-irq-vol w) (logand (aud-wt-irq-vol w) (lognot (ash 1 c))))))
            s))
      (t (aref r (+ b reg))))))

;;; ---- time ---------------------------------------------------------------------------------------------------

(defun gus-set-rate (g rate)
  "the output's rate (the voices' count changed): the frames counted from the last one made"
  (declare (type gus g) (type u32 rate))
  (unless (= rate (gus-rate g))
    (let ((now (+ (gus-fbase g) (floor (* (gus-fdone g) (gus-hz g)) (gus-rate g)))))
      (declare (type u64 now))
      (setf (gus-fbase g) now (gus-fdone g) 0 (gus-rate g) rate (aud-wt-rate (gus-wt g)) rate)
      (aud-src-rate (gus-src g) rate)))
  nil)

(defun tick80 (g)
  (declare (type gus g))
  (when (= (gus-t1on g) 1)
    (setf (gus-t1 g) (+ (gus-t1 g) 1))
    (when (> (gus-t1 g) #xFF)
      (setf (gus-t1 g) (gus-t1l g) (gus-ad-status g) (logior (gus-ad-status g) #x40))
      (when (logbitp 2 (gus-tctrl g)) (setf (gus-ad-status g) (logior (gus-ad-status g) 4)
                                            (gus-irqstatus g) (logior (gus-irqstatus g) 4)))))
  nil)

(defun tick320 (g)
  (declare (type gus g))
  (when (= (gus-t2on g) 1)
    (setf (gus-t2 g) (+ (gus-t2 g) 1))
    (when (> (gus-t2 g) #xFF)
      (setf (gus-t2 g) (gus-t2l g) (gus-ad-status g) (logior (gus-ad-status g) #x20))
      (when (logbitp 3 (gus-tctrl g)) (setf (gus-ad-status g) (logior (gus-ad-status g) 2)
                                            (gus-irqstatus g) (logior (gus-irqstatus g) 8)))))
  nil)

(defun gus-catch-up (g now)
  "the voices' frames and the timers' counts up to the machine's time NOW"
  (declare (type gus g) (type u64 now))
  (when (> now (gus-fbase g))
    (let ((due (floor (* (- now (gus-fbase g)) (gus-rate g)) (gus-hz g))) (run (= (logand (gus-rst g) 3) 3)))
      (declare (type u64 due))
      (loop while (< (gus-fdone g) due) do
        (let ((f (if run (aud-wt-frame (gus-wt g)) 0)))
          (declare (type u32 f))
          (aud-src-frame (gus-src g) (sext 16 (logand f #xFFFF)) (sext 16 (ash f -16))))
        (setf (gus-fdone g) (+ (gus-fdone g) 1)))))
  (when (> now (gus-tbase g))
    (let ((d80 (floor (* (- now (gus-tbase g)) 12500) (gus-hz g)))
          (d320 (floor (* (- now (gus-tbase g)) 3125) (gus-hz g))))
      (declare (type u64 d80 d320))
      (loop while (< (gus-t80 g) d80) do (tick80 g) (setf (gus-t80 g) (+ (gus-t80 g) 1)))
      (loop while (< (gus-t320 g) d320) do (tick320 g) (setf (gus-t320 g) (+ (gus-t320 g) 1)))))
  nil)

(defun gus-line (g)
  "the card's IRQ line"
  (declare (type gus g))
  (let ((w (gus-wt g)) (s (gus-irqstatus g)))
    (declare (type u32 s))
    (if (or (/= (aud-wt-irq-wave w) 0) (/= (aud-wt-irq-vol w) 0)
            (and (logbitp 2 (gus-tctrl g)) (logbitp 2 s)) (and (logbitp 3 (gus-tctrl g)) (logbitp 3 s))
            (and (logbitp 7 s) (logbitp 5 (gus-dmactrl g))))
        1 0)))

(defun gus-next (g now)
  "the machine's time units from NOW to the next 80 us count of a running timer, or to the next frame when a voice
   asks for an IRQ (#xFFFFFFFFFFFFFFFF: none)"
  (declare (type gus g) (type u64 now))
  (let ((n #xFFFFFFFFFFFFFFFF) (w (gus-wt g)))
    (declare (type u64 n))
    (when (or (= (gus-t1on g) 1) (= (gus-t2on g) 1))
      (let ((at (+ (gus-tbase g) (ceiling (* (+ (gus-t80 g) 1) (gus-hz g)) 12500))))
        (declare (type u64 at))
        (setq n (if (> at now) (- at now) 1))))
    (dotimes (v (gus-voices g))
      (when (or (and (/= (logand (aref (aud-wt-mode w) v) +wt-on+) 0) (/= (logand (aref (aud-wt-mode w) v) +wt-irq+) 0))
                (and (/= (logand (aref (aud-wt-vmode w) v) +wtr-on+) 0) (/= (logand (aref (aud-wt-vmode w) v) +wtr-irq+) 0)))
        ;; a voice that may end: its time a frame at a time (the frames to its end are not worked out)
        (let ((at (+ (gus-fbase g) (ceiling (* (+ (gus-fdone g) 1) (gus-hz g)) (gus-rate g)))))
          (declare (type u64 at))
          (setq n (min n (if (> at now) (- at now) 1))))
        (return)))
    n))

;;; ---- DMA ------------------------------------------------------------------------------------------------------

(defun dma-go (g dma val)
  "41h written with bit 0: the transfer from the host into DRAM, to the channel's terminal count"
  (declare (type gus g) (type isadma dma) (type u32 val))
  (if (logbitp 1 val)
      (gus-refuse g 2)
      (let ((ch (isa-card-dma (gus-card g))) (mem (aud-wt-mem (gus-wt g))))
        (declare (type u32 ch))
        (dotimes (k 65536)
          (let ((d (isadma-read dma ch)))
            (declare (type u32 d))
            (when (= d +isadma-none+) (return))
            (if (logbitp 2 val)
                (let ((a (logior (logand (gus-dmaaddr g) #xC0000) (logand (ash (gus-dmaaddr g) 1) #x3FFFE)))
                      (x (logxor (logand d #xFFFF) (if (logbitp 7 val) #x8080 0))))
                  (declare (type u32 a x))
                  (when (< a (gus-ram-size g)) (setf (aref mem a) (logand x #xFF)))
                  (when (< (+ a 1) (gus-ram-size g)) (setf (aref mem (+ a 1)) (ash x -8))))
                (when (< (gus-dmaaddr g) (gus-ram-size g))
                  (setf (aref mem (gus-dmaaddr g)) (logxor (logand d #xFF) (if (logbitp 7 val) #x80 0)))))
            (setf (gus-dmaaddr g) (logand (+ (gus-dmaaddr g) 1) #xFFFFF))
            (when (/= (logand d +isadma-tc+) 0) (return))))
        (setf (gus-dmactrl g) (logand val (lognot #x40)) (gus-irqstatus g) (logior (gus-irqstatus g) #x80))))
  nil)

;;; ---- the global registers --------------------------------------------------------------------------------

(defun g-write (g dma reg val)
  "global register REG (40h-4Fh), its new value VAL (16 bits for 42h-44h, else 8)"
  (declare (type gus g) (type isadma dma) (type u32 reg val))
  (case reg
    (#x41 (if (logbitp 0 val) (dma-go g dma val) (setf (gus-dmactrl g) (logand val (lognot #x40)))))
    (#x42 (setf (gus-dmaaddr g) (logand (ash val 4) #xFFFFF)))
    (#x43 (setf (gus-peek g) (logior (logand (gus-peek g) #xF0000) (logand val #xFFFF))))
    (#x44 (setf (gus-peek g) (logior (logand (gus-peek g) #xFFFF) (ash (logand val #xF) 16))))
    (#x45 (setf (gus-tctrl g) (logand val #xFF))
          (unless (logbitp 2 val) (setf (gus-irqstatus g) (logand (gus-irqstatus g) (lognot 4))))
          (unless (logbitp 3 val) (setf (gus-irqstatus g) (logand (gus-irqstatus g) (lognot 8)))))
    (#x46 (setf (gus-t1 g) (logand val #xFF) (gus-t1l g) (logand val #xFF) (gus-t1on g) 1))
    (#x47 (setf (gus-t2 g) (logand val #xFF) (gus-t2l g) (logand val #xFF) (gus-t2on g) 1))
    ((#x48 #x49) (gus-refuse g 3))
    (#x4C (setf (gus-rst g) (logand val 7))
          (when (= (logand val 1) 0)
            ;; the master reset: the voices stopped, the IRQs cleared
            (let ((w (gus-wt g)))
              (dotimes (v 32) (setf (aref (aud-wt-mode w) v) 0 (aref (aud-wt-vmode w) v) 0))
              (setf (aud-wt-irq-wave w) 0 (aud-wt-irq-vol w) 0 (gus-irqstatus g) 0))))
    (t nil))
  nil)

(defun g-read (g reg)
  (declare (type gus g) (type u32 reg))
  (case reg
    (#x41 (let ((v (logior (gus-dmactrl g) (if (logbitp 7 (gus-irqstatus g)) #x40 0))))
            (declare (type u32 v))
            (setf (gus-irqstatus g) (logand (gus-irqstatus g) (lognot #x80)))
            v))
    (#x45 (gus-tctrl g))
    (#x4C (gus-rst g))
    (t #xFF)))

(defun reg-write (g dma hi v)
  "a byte V at 3x4h (HI 0) or 3x5h (HI 1) into the selected register"
  (declare (type gus g) (type isadma dma) (type u32 hi v))
  (let ((r (gus-global g)) (x (logand v #xFF)))
    (declare (type u32 r x))
    (cond
      ((< r #x10)
       (let* ((b (+ (* (logand (gus-voice g) 31) 16) r)) (old (aref (gus-raw g) b))
              (wide (and (>= r 1) (<= r 11) (/= r 6) (/= r 7) (/= r 8))))
         (declare (type u32 b old))
         (cond (wide (v-write g r (if (= hi 0) (logior (logand old #xFF00) x) (logior (logand old #xFF) (ash x 8)))))
               ((= hi 1) (v-write g r x))
               (t nil))))
      ((or (= r #x42) (= r #x43))
       (let ((old (if (= r #x42) (ash (gus-dmaaddr g) -4) (logand (gus-peek g) #xFFFF))))
         (declare (type u32 old))
         (g-write g dma r (if (= hi 0) (logior (logand old #xFF00) x) (logior (logand old #xFF) (ash x 8))))))
      ((= hi 1) (g-write g dma r x))
      (t nil)))
  nil)

(defun reg-read (g hi)
  (declare (type gus g) (type u32 hi))
  (let ((r (gus-global g)))
    (declare (type u32 r))
    (if (and (>= r #x80) (< r #x90))
        (let ((v (v-read g (- r #x80))))
          (declare (type u32 v))
          ;; an 8-bit register reads the same at both ports
          (if (or (= r #x80) (= r #x8D) (= r #x8E) (= r #x8F) (= r #x86) (= r #x87) (= r #x88) (= r #x8C))
              (logand v #xFF)
              (if (= hi 0) (logand v #xFF) (ash v -8))))
        (if (= hi 1) (g-read g r) #xFF))))

;;; ---- the card ---------------------------------------------------------------------------------------------

(defun gus-reset (g hz out interp ram)
  "the card at power-on: the machine's time counts HZ a second, the output OUT frames by INTERP, RAM bytes of DRAM"
  (declare (type gus g) (type u64 hz) (type u32 out ram) (type u8 interp))
  (setf (gus-hz g) hz (gus-ram-size g) ram (gus-voice g) 0 (gus-global g) 0 (gus-rst g) 0 (gus-dmactrl g) 0
        (gus-tctrl g) 0 (gus-t1on g) 0 (gus-t2on g) 0 (gus-irqstatus g) 0 (gus-ad-status g) 0 (gus-midi g) 0
        (gus-fbase g) 0 (gus-fdone g) 0 (gus-tbase g) 0 (gus-t80 g) 0 (gus-t320 g) 0 (gus-voices g) 14 (gus-rate g) 44100)
  (let ((w (gus-wt g)))
    (setf (aud-wt-voices w) 14 (aud-wt-rate w) 44100 (aud-wt-scale w) +wt-log12+ (aud-wt-irq-wave w) 0
          (aud-wt-irq-vol w) 0)
    (dotimes (v 32)
      (setf (aref (aud-wt-mode w) v) 0 (aref (aud-wt-vmode w) v) 0 (aref (aud-wt-vol w) v) 0 (aref (gus-pan g) v) 7)
      (v-set-pan g v)))
  (dotimes (k 512) (setf (aref (gus-raw g) k) 0))
  (aud-src-set (gus-src g) 44100 out interp)
  nil)

(defun gus-port-p (g port)
  "1 when PORT is the card's: 2x0h-2xFh, 3x0h-3x7h"
  (declare (type gus g) (type u32 port))
  (let ((b (isa-card-iobase (gus-card g))))
    (declare (type u32 b))
    (if (and (= (isa-card-present (gus-card g)) 1)
             (or (and (>= port b) (< port (+ b 16))) (and (>= port (+ b #x100)) (< port (+ b #x108)))))
        1 0)))

(defun gus-read (g port now)
  (declare (type gus g) (type u32 port) (type u64 now))
  (gus-catch-up g now)
  (let ((r (- port (isa-card-iobase (gus-card g)))))
    (declare (type u32 r))
    (case r
      (6 (let ((s (logior (logand (gus-irqstatus g) #x8C) (if (/= (aud-wt-irq-wave (gus-wt g)) 0) #x20 0)
                          (if (/= (aud-wt-irq-vol (gus-wt g)) 0) #x40 0))))
           (declare (type u32 s))
           (if (logbitp 5 (gus-dmactrl g)) s (logand s #x7F))))
      (8 (gus-ad-status g))
      (#x100 2)                                          ; the MIDI UART: ready to send
      (#x101 0)
      (#x102 (gus-voice g))
      (#x103 (gus-global g))
      (#x104 (reg-read g 0))
      (#x105 (reg-read g 1))
      (#x107 (if (< (gus-peek g) (gus-ram-size g)) (aref (aud-wt-mem (gus-wt g)) (gus-peek g)) 0))
      (t #xFF))))

(defun gus-write (g dma port v now)
  (declare (type gus g) (type isadma dma) (type u32 port v) (type u64 now))
  (gus-catch-up g now)
  (let ((r (- port (isa-card-iobase (gus-card g)))) (x (logand v #xFF)))
    (declare (type u32 r x))
    (case r
      (0 (setf (gus-mixctl g) x))
      (8 (setf (gus-adidx g) x))
      (9 (when (= (gus-adidx g) 4)
           (if (logbitp 7 x)
               (setf (gus-ad-status g) 0)
               (setf (gus-t1on g) (logand x 1) (gus-t2on g) (ldb (byte 1 1) x)))))
      (#xB (if (logbitp 6 (gus-mixctl g))
               (let ((irq (case (logand x 7) (1 2) (2 5) (3 3) (4 7) (5 11) (6 12) (7 15) (t 0))))
                 (declare (type u32 irq))
                 (unless (= irq 0) (setf (isa-card-irq (gus-card g)) irq)))
               (let ((ch (case (logand x 7) (1 1) (2 3) (3 5) (4 6) (5 7) (t 0))))
                 (declare (type u32 ch))
                 (unless (= ch 0) (setf (isa-card-dma (gus-card g)) ch)))))
      (#x101 (setf (gus-midi g) (+ (gus-midi g) 1)) (gus-refuse g 1))
      (#x102 (setf (gus-voice g) (logand x 31)))
      (#x103 (setf (gus-global g) x))
      (#x104 (reg-write g dma 0 x))
      (#x105 (reg-write g dma 1 x))
      (#x107 (when (< (gus-peek g) (gus-ram-size g)) (setf (aref (aud-wt-mem (gus-wt g)) (gus-peek g)) x)))
      (t nil)))
  nil)

(defun gus-take (g side)
  "the card's next output frame's SIDE (0 left, taken; 1 right)"
  (declare (type gus g) (type u32 side))
  (aud-src-take (gus-src g) side))
