;;;; spu2.lisp - the SPU2: two cores of 24 voices (src/dev/audio/spu), their mix, 2 MiB of sound RAM, transfers, the interrupt.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PS2TEK] "SPU2 AutoDMA"; [PCSX2] pcsx2/SPU2 (regs.h, defs.h, spu2sys.cpp,
;;;; Dma.cpp, spu2.cpp: read, not copied); [PS2SDK] iop/sound/libsd (voice.c,
;;;; freesd.c, block.c, spu2regs.h) and common/include/libsd-common.h for how
;;;; the IOP drives it.
;;;;
;;;; - The registers: 2 KiB of 16-bit registers, core 0's at 000h-3FFh and
;;;;   core 1's at 400h-75Fh, the common ones (master volumes, S/PDIF, its
;;;;   interrupt flags) at 760h-7FFh. Each core: ATTR at 19Ah (bit 6 the
;;;;   interrupt's enable, bits 4-5 the transfer mode: 1 by hand, 2 a DMA
;;;;   write, 3 a DMA read), IRQA at 19Ch/19Eh and TSA at 1A8h/1AAh (high and
;;;;   low halves of a 20-bit address in halfwords), STD at 1ACh (the
;;;;   transfer port), ADMAS at 1B0h, STATX at 344h. A register keeps what is
;;;;   written; the ones below act on it.
;;;; - The sound RAM: 2 MiB, 2^20 halfwords. A halfword written to STD goes
;;;;   to TSA, which steps (the manual transfer libsd waits on with STATX.10,
;;;;   which it finds clear: here the port takes each halfword at once).
;;;; - DMA, the IOP's channel 4 for core 0 and 7 for core 1: a write takes the
;;;;   halfwords from IOP memory to TSA on, a read gives them back; TSA steps.
;;;;   STATX.10 is set while a DMA runs; at its end STATX.7, DMA ready, is set
;;;;   again when ATTR asks for DMA. A write of ATTR that turns DMA off clears
;;;;   STATX.7 unless a DMA runs; one that turns it on sets it ([PCSX2]
;;;;   spu2sys.cpp's ATTR, Dma.cpp, spu2.cpp's interruptDMA4/7). A plain DMA
;;;;   moves its data at once here.
;;;; - AutoDMA (ADMAS bit 0 for core 0, bit 1 for core 1): DMA writes go to the
;;;;   core's input double buffer (MEMIN) in blocks of 512 halfwords, the first
;;;;   256 to the left buffer, the rest to the right one (2000h + 400h core +
;;;;   100h half, the right ones 200h above), one block a free half ([PS2TEK]
;;;;   "SPU2 AutoDMA"). The half being played frees after 256 samples (48 kHz)
;;;;   and the other plays next, so a DMA of more blocks than free halves ends
;;;;   as they free: the pace is this description's own reading of "double-
;;;;   buffered" *(unverified: no source at hand gives when a half frees)*.
;;;;   Writing ADMAS without the core's bit stops it: its halves free, a DMA
;;;;   waiting on them ends. The block playing is the core's sound data
;;;;   input, a sample each sample (the mix, below).
;;;; - The interrupt: a transfer's halfword at a core's IRQA, with its ATTR.6,
;;;;   sets the core's bit in IRQINFO (7C2h: 4 for core 0, 8 for core 1) and
;;;;   raises the SPU2's line, once until ATTR.6 is cleared, which clears the bit
;;;;   ([PCSX2] spu2sys.cpp's SetIrqCall and ATTR; [PS2SDK] freesd.c's
;;;;   Spu2Interrupt reads IRQINFO and clears ATTR.6 so). [PCSX2]'s DMA meets
;;;;   an IRQA strictly inside its span only, and raises the line at the next
;;;;   sample; here every halfword moved counts, the first too, and the line
;;;;   rises at once *(unverified which the hardware does)*.
;;;; - The voices: each core has a bank of src/dev/audio/spu's 24 (the PS1's voice:
;;;;   ADPCM blocks, the Gaussian table, the ADSR, pitch modulation, noise),
;;;;   run a sample at a time, 48 kHz, whether keyed on or not. A voice's
;;;;   registers ([PCSX2] regs.h, [PS2SDK] spu2regs.h): VOLL, VOLR, PITCH,
;;;;   ADSR1, ADSR2, ENVX, VOLXL, VOLXR at 16 bytes a voice from the core's
;;;;   000h (ENVX reads the envelope, VOLXL and VOLXR the volumes' levels);
;;;;   its addresses, 20 bits in halfwords, high half first, at 1C0h + 12
;;;;   bytes a voice: SSA (the start), LSAX (the repeat address, read and
;;;;   written), NAX (where it reads: its block's address + 1 + a halfword
;;;;   every four samples played, as [PCSX2]'s NextA runs; a write of NAX is
;;;;   refused, said once). PMON (180h), NON (184h), KON (1A0h) and KOFF
;;;;   (1A4h) hold voices 0-15 in their first halfword, 16-23 in the second.
;;;;   KON keys a voice on at SSA's block at once ([PCSX2] starts it two
;;;;   samples later); ENDX (340h) reads the voices that met a loop end, a
;;;;   write of a half clears that half ([PCSX2] spu2sys.cpp). The noise
;;;;   clock is ATTR's bits 8-13, taken as the PS1's shift and step
;;;;   *(unverified: [PCSX2] has a generator of another form)*.
;;;; - A voice's read of a block touches its eight halfwords: the interrupt
;;;;   of a core whose IRQA is one of them. [PCSX2] meets them a halfword
;;;;   every four samples; here all come with the block's first sample, up to
;;;;   24 samples early *(this description's reading: the bank reads a block
;;;;   whole)*. A repeat address written through LSAX is replaced by the
;;;;   next block with the loop start flag, as on the PS1 *([PCSX2] keeps
;;;;   the written one until the next key on; unverified)*.
;;;; - The mix, a sample ([PCSX2] Mixer.cpp's spu2Mix and V_Core::Mix, read
;;;;   for the order and the gates): a voice's output times its volumes'
;;;;   levels, summed for the voices VMIXL and VMIXR (188h, 190h) name; MMIX
;;;;   (198h) gates what goes on: the voices (bits 11 and 10, left and
;;;;   right), the core's sound data input (7 and 6: AutoDMA's block playing,
;;;;   times BVOL; its read touches the two halfwords, as a transfer's)
;;;;   and the external input (3 and 2). The sum, clamped, times
;;;;   the master volume MVOL. Core 0's output is core 1's external input,
;;;;   times AVOL; core 1's output is the SPU2's, a stereo frame a sample in
;;;;   SPU2-OUT, which the machine takes 256 at a time. MMIX resets to FF0h
;;;;   and FFCh ([PCSX2]: "PS2 confirmed").
;;;; - The capture areas ([PCSX2] Mixer.cpp: MixVoice, V_Core::Mix, spu2Mix):
;;;;   each sample the SPU2 writes, at a position that counts 0 to 1FFh,
;;;;   the output of each core's voices 1 and 3 (400h and 600h, core 1's at
;;;;   C00h and E00h), core 0's output left and right (800h, A00h), and each
;;;;   core's voices' mixes: dry left and right (1000h and 1200h; core 1's
;;;;   1800h and 1A00h) and wet, the voices VMIXEL and VMIXER name (1400h
;;;;   and 1600h; 1C00h and 1E00h). A write there at a core's IRQA raises its
;;;;   interrupt as a transfer's does: with IRQA in a capture area a driver
;;;;   has an interrupt every 512 samples, and with four addresses in turn
;;;;   one every 128.
;;;; Not described yet: the effects (the wet mix is captured and goes no
;;;; further, MMIX's wet bits and EVOL are kept), ATTR's mute bit, S/PDIF.
;;;;
;;;; The machine maps the registers, gives each channel's DMA to SPU2-DMA-START,
;;;; moves the SPU2's time in samples (SPU2-ADVANCE, at most the frames
;;;; SPU2-OUT has room for; SPU2-TO-EVENT), and takes the DMA ends, the
;;;; interrupts and the frames (SPU2-TAKE-DMA-ENDS, SPU2-TAKE-IRQ, SPU2-OUT).

(in-package :dev.audio.spu2)

(defconstant +spu2-never+ #xFFFFFFFF)
(defconstant +spu2-ram-words+ #x100000)
(defconstant +spu2-batch+ 32)

(defstruct (spu2 (:conc-name spu2-))
  (ram (make-array #x100000 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (1048576)))
  (regs (make-array #x400 :element-type '(unsigned-byte 16) :initial-element 0)
   :type (simple-array (unsigned-byte 16) (1024)))
  (tsa (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  ;; AutoDMA, a core each: the halves holding a block (a bit each), the half playing and the samples it has
  ;; left (0: none plays), the half the next block fills, and a DMA waiting for a free half (its flat source and
  ;; the halfwords left)
  (filled (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (play (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (left (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (fill (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (src (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (pending (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (irq 0 :type (unsigned-byte 32))         ; the cores whose interrupt came, a bit each
  (dma-ends 0 :type (unsigned-byte 32))    ; the cores whose waiting DMA ended, a bit each
  ;; the voices, a bank a core
  (voices0 (make-spu-voices) :type spu-voices)
  (voices1 (make-spu-voices) :type spu-voices)
  ;; a core's voices' mixes this sample, dry and wet, and its sound data input, left and right
  (mixl 0 :type (signed-byte 32))
  (mixr 0 :type (signed-byte 32))
  (wetl 0 :type (signed-byte 32))
  (wetr 0 :type (signed-byte 32))
  (inl 0 :type (signed-byte 32))
  (inr 0 :type (signed-byte 32))
  (cap 0 :type (unsigned-byte 32))         ; the capture areas' position, 0-1FFh
  ;; the output: stereo frames, left then right, 256 at most until the machine takes them (sets OUT-N to 0)
  (out (make-array 512 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (512)))
  (out-n 0 :type (unsigned-byte 32))
  (said 0 :type (unsigned-byte 32))        ; what was refused and said, a bit each
  ;; 32-sample batch scratch buffers for voice-outer mixing (reused across cores 0 and 1)
  (b-dry-l (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-dry-r (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-wet-l (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-wet-r (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-noise (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-prev  (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-cap1  (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-cap3  (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-ext-l (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32)))
  (b-ext-r (make-array 32 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (32))))

;; registers, by their halfword index: a core's at its base (0 or 200h) + these
(defconstant +r-pmon+ #xC0)              ; two halfwords each: voices 0-15, then 16-23
(defconstant +r-non+ #xC2)
(defconstant +r-vmixl+ #xC4)
(defconstant +r-vmixel+ #xC6)
(defconstant +r-vmixr+ #xC8)
(defconstant +r-vmixer+ #xCA)
(defconstant +r-mmix+ #xCC)
(defconstant +r-attr+ #xCD)
(defconstant +r-kon+ #xD0)
(defconstant +r-koff+ #xD2)
(defconstant +r-voice-addr+ #xE0)        ; 6 halfwords a voice: SSA, LSAX, NAX, the high half first
;; the common registers, 14h halfwords a core from 3B0h: MVOLL, MVOLR, EVOLL, EVOLR, AVOLL, AVOLR, BVOLL, BVOLR
(defconstant +r-mvol+ #x3B0)
(defconstant +r-irqa-hi+ #xCE)
(defconstant +r-irqa-lo+ #xCF)
(defconstant +r-tsa-hi+ #xD4)
(defconstant +r-tsa-lo+ #xD5)
(defconstant +r-std+ #xD6)
(defconstant +r-admas+ #xD8)
(defconstant +r-endx+ #x1A0)             ; voices 0-15, then 16-23
(defconstant +r-statx+ #x1A2)
(defconstant +r-irqinfo+ #x3E1)          ; 7C2h, common

(defmacro spu2-reg (s i) `(aref (spu2-regs ,s) ,i))

(defun spu2-statx (s core)
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (spu2-reg s (+ (* core #x200) +r-statx+)))

(defun set-statx (s core v)
  (declare (type spu2 s) (type (unsigned-byte 32) core v))
  (setf (spu2-reg s (+ (* core #x200) +r-statx+)) (logand v #xFFFF))
  nil)

(defun dma-mode (s core)
  "the core's transfer mode, ATTR bits 4-5"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (ldb (byte 2 4) (spu2-reg s (+ (* core #x200) +r-attr+))))

(defun spu2-reset (s)
  "the SPU2 at the IOP's reset: registers 0 but STATX's DMA ready and MMIX, every voice off, no transfer, no AutoDMA"
  (declare (type spu2 s))
  (dotimes (i #x400) (setf (spu2-reg s i) 0))
  (spuv-reset (spu2-voices0 s))
  (spuv-reset (spu2-voices1 s))
  (setf (spu2-reg s +r-mmix+) #xFF0 (spu2-reg s (+ #x200 +r-mmix+)) #xFFC
        (spu2-mixl s) 0 (spu2-mixr s) 0 (spu2-wetl s) 0 (spu2-wetr s) 0 (spu2-inl s) 0 (spu2-inr s) 0
        (spu2-cap s) 0 (spu2-out-n s) 0)
  (dotimes (c 2)
    (set-statx s c #x80)
    (setf (aref (spu2-tsa s) c) 0 (aref (spu2-filled s) c) 0 (aref (spu2-play s) c) 0 (aref (spu2-left s) c) 0
          (aref (spu2-fill s) c) 0 (aref (spu2-src s) c) 0 (aref (spu2-pending s) c) 0))
  (setf (spu2-irq s) 0 (spu2-dma-ends s) 0)
  nil)

(defun irqa (s core)
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (let ((b (* core #x200)))
    (logand (logior (ash (spu2-reg s (+ b +r-irqa-hi+)) 16) (spu2-reg s (+ b +r-irqa-lo+))) #xFFFFF)))

(defun irq-active-mask (s)
  "2-bit mask of cores with IRQ enabled (ATTR.6) and not yet flagged in IRQINFO"
  (declare (type spu2 s))
  (let ((ii (spu2-reg s +r-irqinfo+)) (m 0))
    (declare (type (unsigned-byte 32) ii m))
    (when (and (logbitp 6 (spu2-reg s +r-attr+)) (not (logbitp 2 ii)))
      (setq m 1))
    (when (and (logbitp 6 (spu2-reg s (+ #x200 +r-attr+))) (not (logbitp 3 ii)))
      (setq m (logior m 2)))
    m))

(defun irq-trigger (s core)
  "raise CORE's IRQINFO flag and pending IRQ bit"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (if (= core 0)
      (setf (spu2-reg s +r-irqinfo+) (logior (spu2-reg s +r-irqinfo+) 4)
            (spu2-irq s) (logior (spu2-irq s) 1))
      (setf (spu2-reg s +r-irqinfo+) (logior (spu2-reg s +r-irqinfo+) 8)
            (spu2-irq s) (logior (spu2-irq s) 2)))
  nil)

(defun touch (s a)
  "a transfer reached halfword A: the interrupt of a core whose IRQA it is, enabled and not already flagged"
  (declare (type spu2 s) (type (unsigned-byte 32) a))
  (let ((m (irq-active-mask s)))
    (declare (type (unsigned-byte 32) m))
    (when (/= m 0)
      (when (and (logbitp 0 m) (= (irqa s 0) a)) (irq-trigger s 0))
      (when (and (logbitp 1 m) (= (irqa s 1) a)) (irq-trigger s 1))))
  nil)

(defun touch-block (s a)
  "a voice read the 8 halfwords starting at A: trigger any active core whose IRQA lies in [A, A+7]"
  (declare (type spu2 s) (type (unsigned-byte 32) a))
  (let ((m (irq-active-mask s)))
    (declare (type (unsigned-byte 32) m))
    (when (/= m 0)
      (when (and (logbitp 0 m) (< (logand (- (irqa s 0) a) #xFFFFF) 8)) (irq-trigger s 0))
      (when (and (logbitp 1 m) (< (logand (- (irqa s 1) a) #xFFFFF) 8)) (irq-trigger s 1))))
  nil)

(defun put (s core h)
  "halfword H to the core's TSA, which steps"
  (declare (type spu2 s) (type (unsigned-byte 32) core h))
  (let ((a (aref (spu2-tsa s) core)))
    (setf (aref (spu2-ram s) a) (logand h #xFFFF))
    (touch s a)
    (setf (aref (spu2-tsa s) core) (logand (+ a 1) #xFFFFF)))
  nil)

;;; ---- the voices ---------------------------------------------------------------------------

(defun voice-block (s b v)
  "voice V of bank B reads the block at its address: its eight halfwords touched, then decoded"
  (declare (type spu2 s) (type spu-voices b) (type (unsigned-byte 8) v))
  (let ((a (aref (spuv-addr b) v)) (blk (spuv-block b)) (ram (spu2-ram s)))
    (declare (type (unsigned-byte 32) a))
    (touch-block s a)
    (dotimes (k 8)
      (let ((h (aref ram (+ a k))))
        (setf (aref blk (* 2 k)) (logand h #xFF) (aref blk (+ (* 2 k) 1)) (ash h -8))))
    (spuv-decode b v a))
  nil)

(defun voice-block-fast (s b v)
  "decode voice V's 8-halfword ADPCM block directly from SPU2-RAM (bit-exact with VOICE-BLOCK)"
  (declare (type spu2 s) (type spu-voices b) (type (unsigned-byte 8) v))
  (let* ((a (aref (spuv-addr b) v))
         (ram (spu2-ram s))
         (o (* 32 v))
         (buf (spuv-buf b))
         (w0 (aref ram a))
         (hdr (logand w0 #xFF))
         (fl (ash w0 -8))
         (p1 (aref (spuv-prev1 b) v))
         (p2 (aref (spuv-prev2 b) v)))
    (declare (type (unsigned-byte 32) a o w0 hdr fl) (type (signed-byte 32) p1 p2))
    (touch-block s a)
    (setf (aref (spuv-flags b) v) fl)
    (setf (aref buf o) (aref buf (+ o 28))
          (aref buf (+ o 1)) (aref buf (+ o 29))
          (aref buf (+ o 2)) (aref buf (+ o 30)))
    (with-adpcm (xa hdr (logand (ash hdr -4) 7)) (p1 p2)
      (dotimes (j 7)
        (let ((h (aref ram (+ a 1 j)))
              (dst (+ o 3 (* 4 j))))
          (declare (type (unsigned-byte 32) h dst))
          (setf (aref buf dst) (adpcm-next h)
                (aref buf (+ dst 1)) (adpcm-next (ash h -4))
                (aref buf (+ dst 2)) (adpcm-next (ash h -8))
                (aref buf (+ dst 3)) (adpcm-next (ash h -12))))))
    (setf (aref (spuv-prev1 b) v) p1 (aref (spuv-prev2 b) v) p2)
    (when (logbitp 2 fl)
      (setf (aref (spuv-repeat b) v) a)))
  nil)

(defun voice-block-silent (s b v)
  "silent voice V (env 0, phase 0 or 4): touch [addr..addr+7] for IRQ and update flags/repeat without decoding ADPCM"
  (declare (type spu2 s) (type spu-voices b) (type (unsigned-byte 8) v))
  (let* ((a (aref (spuv-addr b) v))
         (fl (ash (aref (spu2-ram s) a) -8)))
    (declare (type (unsigned-byte 32) a fl))
    (touch-block s a)
    (setf (aref (spuv-flags b) v) fl)
    (when (logbitp 2 fl)
      (setf (aref (spuv-repeat b) v) a)))
  nil)

(defun voice-nax (b v)
  "where voice V of bank B reads: its block's address + 1 + a halfword every four samples played"
  (declare (type spu-voices b) (type (unsigned-byte 32) v))
  (logand (+ (aref (spuv-addr b) v) 1 (ash (min 27 (ash (aref (spuv-counter b) v) -12)) -2)) #xFFFFF))

(defun nax-refused (s)
  (declare (type spu2 s))
  (unless (logbitp 0 (spu2-said s))
    (setf (spu2-said s) (logior (spu2-said s) 1))
    (say 0 "spu2: a write of a voice's NAX is refused: the voice reads on where it was (said once)"))
  nil)

(defmacro spu2-bank (s core) `(if (= ,core 0) (spu2-voices0 ,s) (spu2-voices1 ,s)))

(defmacro core-reg (s core i) `(spu2-reg ,s (+ (* ,core #x200) ,i)))

(defun keys-on (s core half h)
  "KON's halfword HALF (0: voices 0-15, 1: 16-23): each voice of H starts at its SSA's block"
  (declare (type spu2 s) (type (unsigned-byte 32) core half h))
  (let ((b (spu2-bank s core)))
    (dotimes (k (if (= half 0) 16 8))
      (when (logbitp k h)
        (let* ((v (+ (* 16 half) k)) (a (+ (* core #x200) +r-voice-addr+ (* 6 v))))
          (spuv-key-on b v (logand (logior (ash (logand (spu2-reg s a) #xF) 16) (spu2-reg s (+ a 1))) #xFFFF8))
          (voice-block s b v)))))
  nil)

(defun keys-off (s core half h)
  (declare (type spu2 s) (type (unsigned-byte 32) core half h))
  (let ((b (spu2-bank s core)))
    (dotimes (k (if (= half 0) 16 8))
      (when (logbitp k h) (spuv-key-off b (+ (* 16 half) k)))))
  nil)

(defun capture-touch (s cap samples)
  "check if any active core's IRQA lies in the capture areas (#x400..#x1FFF) within SAMPLES starting at CAP"
  (declare (type spu2 s) (type (unsigned-byte 32) cap samples))
  (let ((m (irq-active-mask s)))
    (declare (type (unsigned-byte 32) m))
    (when (/= m 0)
      (when (logbitp 0 m)
        (let ((iq (irqa s 0)))
          (declare (type (unsigned-byte 32) iq))
          (when (and (>= iq #x400) (< iq #x2000)
                     (<= (+ (logand (- (logand iq #x1FF) cap) #x1FF) 1) samples))
            (irq-trigger s 0))))
      (when (logbitp 1 m)
        (let ((iq (irqa s 1)))
          (declare (type (unsigned-byte 32) iq))
          (when (and (>= iq #x400) (< iq #x2000)
                     (<= (+ (logand (- (logand iq #x1FF) cap) #x1FF) 1) samples))
            (irq-trigger s 1))))))
  nil)

(defun voice-silent-p (b v)
  "voice V has zero envelope and cannot become audible without key-on"
  (declare (type spu-voices b) (type (unsigned-byte 8) v))
  (let ((ph (aref (spuv-phase b) v)))
    (declare (type (unsigned-byte 8) ph))
    (and (= (aref (spuv-env b) v) 0) (or (= ph 0) (= ph 4)))))

(define-spu-voice spu2-voice (b v)
  :pitch (spu2-reg s (+ base (* 8 v) 2)) :modulated (if (and (> v 0) (logbitp v pmon)) 1 0) :noise (bit-at non v)
  :adsr1 (spu2-reg s (+ base (* 8 v) 3)) :adsr2 (spu2-reg s (+ base (* 8 v) 4))
  :amps ((if (logbitp v vmixl) (spu-volume-level (spu2-reg s (+ base (* 8 v)))) 0)
         (if (logbitp v vmixr) (spu-volume-level (spu2-reg s (+ base (* 8 v) 1))) 0)
         (if (logbitp v vmixel) (spu-volume-level (spu2-reg s (+ base (* 8 v)))) 0)
         (if (logbitp v vmixer) (spu-volume-level (spu2-reg s (+ base (* 8 v) 1))) 0))
  ;; voices 1 and 3 are captured
  :taken ((:do (when (= v 1) (setf (aref ram (+ (if (= core 0) #x400 #xC00) cap)) (logand (aref (spuv-out b) v) #xFFFF))))
          (:do (when (= v 3) (setf (aref ram (+ (if (= core 0) #x600 #xE00) cap)) (logand (aref (spuv-out b) v) #xFFFF)))))
  :block-step 8 :mask #xFFFFF :fetch (voice-block s b v)
  :silent (voice-silent-p b v) :fetch-silent (voice-block-silent s b v))

;; behind a core's voices: their sums, clamped, are the core's dry and wet mix and go into its capture areas
(defvoice spu2-core-sums ()
  (:set (spu2-mixl s) (clamp16 suml))
  (:set (spu2-mixr s) (clamp16 sumr))
  (:set (spu2-wetl s) (clamp16 wetl))
  (:set (spu2-wetr s) (clamp16 wetr))
  (:let (a u32 (+ (if (= core 0) #x1000 #x1800) cap)))
  (:set (aref ram a) (logand (spu2-mixl s) #xFFFF))
  (:set (aref ram (+ a #x200)) (logand (spu2-mixr s) #xFFFF))
  (:set (aref ram (+ a #x400)) (logand (spu2-wetl s) #xFFFF))
  (:set (aref ram (+ a #x600)) (logand (spu2-wetr s) #xFFFF)))

(defun core-voices (s core b)
  "a sample of CORE's 24 voices (bank B): their mixes, dry into MIXL and MIXR, wet into WETL and WETR; the outputs of
   voices 1 and 3 captured"
  (declare (type spu2 s) (type (unsigned-byte 32) core) (type spu-voices b))
  (let* ((base (* core #x200)) (attr (spu2-reg s (+ base +r-attr+)))
         (pmon (logior (spu2-reg s (+ base +r-pmon+)) (ash (spu2-reg s (+ base +r-pmon+ 1)) 16)))
         (non (logior (spu2-reg s (+ base +r-non+)) (ash (spu2-reg s (+ base +r-non+ 1)) 16)))
         (vmixl (logior (spu2-reg s (+ base +r-vmixl+)) (ash (spu2-reg s (+ base +r-vmixl+ 1)) 16)))
         (vmixr (logior (spu2-reg s (+ base +r-vmixr+)) (ash (spu2-reg s (+ base +r-vmixr+ 1)) 16)))
         (vmixel (logior (spu2-reg s (+ base +r-vmixel+)) (ash (spu2-reg s (+ base +r-vmixel+ 1)) 16)))
         (vmixer (logior (spu2-reg s (+ base +r-vmixer+)) (ash (spu2-reg s (+ base +r-vmixer+ 1)) 16)))
         (cap (spu2-cap s)) (ram (spu2-ram s))
         (suml 0) (sumr 0) (wetl 0) (wetr 0))
    (declare (type (unsigned-byte 32) base attr pmon non vmixl vmixr vmixel vmixer cap)
             (type (signed-byte 32) suml sumr wetl wetr))
    (spuv-noise-step b (bit-field attr 10 4) (+ 4 (bit-field attr 8 2)))
    (voices-sound (spu2-voice spu2-core-sums) suml sumr wetl wetr))
  nil)

(defun core-input (s core)
  "the sound data input of CORE this sample into INL and INR: AutoDMA's block playing, read where it plays, times
   BVOL; nothing when none plays"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (let ((left (aref (spu2-left s) core)))
    (declare (type (unsigned-byte 32) left))
    (if (= left 0)
        (setf (spu2-inl s) 0 (spu2-inr s) 0)
        (let ((a (+ #x2000 (* core #x400) (* (aref (spu2-play s) core) #x100) (- 256 left)))
              (v (+ +r-mvol+ (* core #x14) 6)))
          (declare (type (unsigned-byte 32) a v))
          (touch s a)
          (touch s (+ a #x200))
          (setf (spu2-inl s) (ash (* (sext 16 (aref (spu2-ram s) a)) (sext 16 (spu2-reg s v))) -15)
                (spu2-inr s) (ash (* (sext 16 (aref (spu2-ram s) (+ a #x200))) (sext 16 (spu2-reg s (+ v 1)))) -15)))))
  nil)

;; a core's output: its voices' dry mix, its sound data input and the external input EXT-L EXT-R, each side of each as
;; MMIX lets it through, then, clamped, the master volume; OUT-L OUT-R take it
(defvoice spu2-mmix ()
  (:let (mmix u32 (spu2-reg s (+ (* core #x200) +r-mmix+))))
  (:branch (:while (logbitp 11 mmix)) (:send sum-l (spu2-mixl s)))
  (:branch (:while (logbitp 10 mmix)) (:send sum-r (spu2-mixr s)))
  (:branch (:while (logbitp 7 mmix)) (:send sum-l (spu2-inl s)))
  (:branch (:while (logbitp 6 mmix)) (:send sum-r (spu2-inr s)))
  (:branch (:while (logbitp 3 mmix)) (:send sum-l ext-l))
  (:branch (:while (logbitp 2 mmix)) (:send sum-r ext-r)))

(defvoice spu2-mvol ()
  (:set out-l (ash (* (clamp16 sum-l) (spu-volume-level (spu2-reg s (+ +r-mvol+ (* core #x14))))) -15))
  (:set out-r (ash (* (clamp16 sum-r) (spu-volume-level (spu2-reg s (+ +r-mvol+ (* core #x14) 1)))) -15)))

(defun spu2-sample (s)
  "a sample of both cores: core 0's output, captured, times AVOL is core 1's external input; core 1's is a frame of
   SPU2-OUT; then the capture areas' position a sample on"
  (declare (type spu2 s))
  (let ((cap (spu2-cap s)) (ram (spu2-ram s))
        (core 0) (ext-l 0) (ext-r 0) (out-l 0) (out-r 0))
    (declare (type (unsigned-byte 32) cap core) (type (signed-byte 32) ext-l ext-r out-l out-r))
    (capture-touch s cap 1)
    (core-voices s 0 (spu2-voices0 s))
    (core-input s 0)
    (voices-sound (spu2-mmix spu2-mvol))
    (setf (aref ram (+ #x800 cap)) (logand out-l #xFFFF)
          (aref ram (+ #xA00 cap)) (logand out-r #xFFFF))
    (core-voices s 1 (spu2-voices1 s))
    (core-input s 1)
    (setq core 1
          ext-l (ash (* out-l (sext 16 (spu2-reg s (+ +r-mvol+ #x14 4)))) -15)
          ext-r (ash (* out-r (sext 16 (spu2-reg s (+ +r-mvol+ #x14 5)))) -15))
    (voices-sound (spu2-mmix spu2-mvol))
    (let ((n (spu2-out-n s)))
      (declare (type (unsigned-byte 32) n))
      (when (< n 256)
        (setf (aref (spu2-out s) (* 2 n)) (clamp16 out-l) (aref (spu2-out s) (+ (* 2 n) 1)) (clamp16 out-r)
              (spu2-out-n s) (+ n 1))))
    (setf (spu2-cap s) (logand (+ cap 1) #x1FF)))
  nil)

(defun attr-written (s core before v)
  "ATTR was BEFORE and is V: the interrupt's enable, and the transfer mode going to 0 or from it"
  (declare (type spu2 s) (type (unsigned-byte 32) core before v))
  (let ((old (ldb (byte 2 4) before)) (new (ldb (byte 2 4) v)) (st (spu2-statx s core)))
    (declare (type (unsigned-byte 32) old new st))
    (unless (logbitp 6 v)
      (setf (spu2-reg s +r-irqinfo+) (logand (spu2-reg s +r-irqinfo+) (if (= core 0) #xFFFB #xFFF7))))
    (cond ((and (= new 0) (not (logbitp 10 st))) (set-statx s core (logand st (lognot #x80))))
          ((and (= old 0) (/= new 0)) (set-statx s core (logior st #x80)))))
  nil)

(defun adma-on-p (s core)
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (logbitp core (spu2-reg s (+ (* core #x200) +r-admas+))))

(defun dma-end (s core)
  "a DMA of the core ended: STATX.10 clear, STATX.7 set when ATTR asks for DMA"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (let ((st (logand (spu2-statx s core) (lognot #x400))))
    (set-statx s core (if (/= (dma-mode s core) 0) (logior st #x80) st)))
  nil)

(defun adma-stop (s core)
  "AutoDMA off: the halves free, nothing plays, a DMA waiting on them ends"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (setf (aref (spu2-filled s) core) 0 (aref (spu2-left s) core) 0 (aref (spu2-fill s) core) 0)
  (unless (= (aref (spu2-pending s) core) 0)
    (setf (aref (spu2-pending s) core) 0 (spu2-dma-ends s) (logior (spu2-dma-ends s) (if (= core 0) 1 2)))
    (dma-end s core))
  nil)

;;; The registers, by byte offsets. One keeps what is written (:rest); those named here do more. A core's first.
(defdevice spu2-core :size #x400 :width 16 :state (spu2 s :declared t) :with ((core (unsigned-byte 32)))
  :rest (core-reg s core (ash off -1)) :rest-write ((setf (core-reg s core (ash off -1)) v)))
;; a voice's ENVX, VOLXL and VOLXR: the envelope and the volumes' levels, whatever was written there
(defdevreg spu2-core envx (#x00A :count 24 :stride 16) :place (core-reg s core (+ (* 8 i) 5))
  :read (logand (aref (spuv-env (spu2-bank s core)) i) #xFFFF))
(defdevreg spu2-core volx (#x00C :count (2 24) :stride (2 16)) :place (core-reg s core (+ (* 8 i1) i0 6))
  :read (logand (spu-volume-level (core-reg s core (+ (* 8 i1) i0))) #xFFFF))
(defdevreg spu2-core attr #x19A :place (core-reg s core +r-attr+) :write ((attr-written s core old v)))
(defdevreg spu2-core kon (#x1A0 :count 2) :place (core-reg s core (+ +r-kon+ i)) :write ((keys-on s core i v)))
(defdevreg spu2-core koff (#x1A4 :count 2) :place (core-reg s core (+ +r-koff+ i)) :write ((keys-off s core i v)))
(defdevreg spu2-core tsa-hi #x1A8 :place (ldb (byte 16 16) (aref (spu2-tsa s) core)) :keep #xF)
(defdevreg spu2-core tsa-lo #x1AA :place (ldb (byte 16 0) (aref (spu2-tsa s) core)))
(defdevreg spu2-core std #x1AC :place (core-reg s core +r-std+) :access :ro :write ((put s core v)))
(defdevreg spu2-core admas #x1B0 :place (core-reg s core +r-admas+)
  :write ((unless (logbitp core v) (adma-stop s core))))
;; a voice's addresses, 12 bytes a voice: SSA (kept), LSAX the repeat address, NAX where it reads
(defdevreg spu2-core lsax-hi (#x1C4 :count 24 :stride 12)
  :place (ldb (byte 16 16) (aref (spuv-repeat (spu2-bank s core)) i)) :keep #xF)
(defdevreg spu2-core lsax-lo (#x1C6 :count 24 :stride 12)
  :place (ldb (byte 16 0) (aref (spuv-repeat (spu2-bank s core)) i)) :keep #xFFF8)
(defdevreg spu2-core nax-hi (#x1C8 :count 24 :stride 12) :access :ro
  :read (ash (voice-nax (spu2-bank s core) i) -16) :write ((nax-refused s)))
(defdevreg spu2-core nax-lo (#x1CA :count 24 :stride 12) :access :ro
  :read (logand (voice-nax (spu2-bank s core) i) #xFFFF) :write ((nax-refused s)))
;; the voices that met a loop's end: a write of a half, whatever it is, clears that half's
(defdevreg spu2-core endx-lo #x340 :access :ro :place (ldb (byte 16 0) (spuv-endx (spu2-bank s core)))
  :write ((setf (spuv-endx (spu2-bank s core)) (logand (spuv-endx (spu2-bank s core)) #xFF0000))))
(defdevreg spu2-core endx-hi #x342 :access :ro :place (ldb (byte 16 16) (spuv-endx (spu2-bank s core)))
  :write ((setf (spuv-endx (spu2-bank s core)) (logand (spuv-endx (spu2-bank s core)) #xFFFF))))
(defdevreg spu2-core statx #x344 :access :ro :place (core-reg s core +r-statx+))
(define-device-access spu2-core)

;;; Both cores', and from 760h the common ones
(defdevice spu2-chip :size #x800 :width 16 :state (spu2 s :declared t)
  :rest (spu2-core-read s (ldb (byte 1 10) off) (logand off #x3FE))
  :rest-write ((spu2-core-write s (ldb (byte 1 10) off) (logand off #x3FE) v)))
(defdevreg spu2-chip common (#x760 :count 80) :place (spu2-reg s (+ +r-mvol+ i)))
(define-device-access spu2-chip :read spu2-read16 :write spu2-write16)

(defun adma-fill (s core)
  "blocks of the DMA waiting on the core's AutoDMA into its free halves; the DMA ends with its last halfword"
  (declare (type spu2 s) (type (unsigned-byte 32) core))
  (loop
    (let ((half (aref (spu2-fill s) core)) (n (aref (spu2-pending s) core)))
      (declare (type (unsigned-byte 32) half n))
      (when (or (= n 0) (logbitp half (aref (spu2-filled s) core))) (return))
      (let ((src (aref (spu2-src s) core)) (k (min n 512))
            (lbase (+ #x2000 (* core #x400) (* half #x100))))
        (declare (type (unsigned-byte 32) src k lbase))
        (dotimes (j k)
          (let ((a (if (< j 256) (+ lbase j) (+ lbase #x200 (- j 256)))))
            (setf (aref (spu2-ram s) a) (mem-read 16 (+ src (* 2 j)) :le))
            (touch s a)))
        (setf (aref (spu2-src s) core) (+ src (* 2 k)) (aref (spu2-pending s) core) (- n k)
              (aref (spu2-filled s) core) (logior (aref (spu2-filled s) core) (if (= half 0) 1 2))
              (aref (spu2-fill s) core) (logxor half 1))
        ;; nothing playing: this half starts
        (when (= (aref (spu2-left s) core) 0)
          (setf (aref (spu2-play s) core) half (aref (spu2-left s) core) 256))
        (when (= (aref (spu2-pending s) core) 0)
          (setf (spu2-dma-ends s) (logior (spu2-dma-ends s) (if (= core 0) 1 2)))
          (dma-end s core)))))
  nil)

(defun spu2-dma-start (s core write src n)
  "the core's DMA (channel 4 or 7) of N halfwords: WRITE 1 from the flat address SRC to the SPU2, 0 back to it
   -> 1 when it ended at once, 0 when it waits for AutoDMA's halves (SPU2-TAKE-DMA-ENDS says when it ends)"
  (declare (type spu2 s) (type (unsigned-byte 32) core write src n))
  (set-statx s core (logior (logand (spu2-statx s core) (lognot #x80)) #x400))
  (cond ((and (= write 1) (adma-on-p s core))
         (setf (aref (spu2-src s) core) src (aref (spu2-pending s) core) n)
         (adma-fill s core)
         (if (= (aref (spu2-pending s) core) 0)
             (progn (setf (spu2-dma-ends s) (logand (spu2-dma-ends s) (if (= core 0) 2 1))) 1)
             0))
        ((= write 1)
         (dotimes (j n) (put s core (mem-read 16 (+ src (* 2 j)) :le)))
         (dma-end s core)
         1)
        (t
         (dotimes (j n)
           (let ((a (aref (spu2-tsa s) core)))
             (mem-write 16 (+ src (* 2 j)) (aref (spu2-ram s) a) :le)
             (touch s a)
             (setf (aref (spu2-tsa s) core) (logand (+ a 1) #xFFFFF))))
         (dma-end s core)
         1)))

(defun adma-sample (s c)
  "a sample of core C's AutoDMA: the half playing a sample on; played, it frees, the other plays if it holds a
   block, and a waiting DMA fills what is free"
  (declare (type spu2 s) (type (unsigned-byte 32) c))
  (when (> (aref (spu2-left s) c) 0)
    (setf (aref (spu2-left s) c) (- (aref (spu2-left s) c) 1))
    (when (= (aref (spu2-left s) c) 0)
      (let ((h (aref (spu2-play s) c)))
        (setf (aref (spu2-filled s) c) (logand (aref (spu2-filled s) c) (if (= h 0) 2 1)))
        (when (logbitp (logxor h 1) (aref (spu2-filled s) c))
          (setf (aref (spu2-play s) c) (logxor h 1) (aref (spu2-left s) c) 256)))
      (adma-fill s c)))
  nil)

(defun all-silent-p (s)
  "true when AutoDMA is idle on both cores and all 48 voices have zero envelope in phase 0 or 4"
  (declare (type spu2 s))
  (when (or (/= (aref (spu2-left s) 0) 0) (/= (aref (spu2-left s) 1) 0))
    (return-from all-silent-p nil))
  (let ((b0 (spu2-voices0 s)) (b1 (spu2-voices1 s)))
    (dotimes (v 24)
      (unless (and (voice-silent-p b0 v) (voice-silent-p b1 v))
        (return-from all-silent-p nil))))
  t)

(defun silent-voices-may-hit-cap-p (s samples)
  "conservative check whether any voice could read inside the capture area (#x400..#x1FFF) within SAMPLES"
  (declare (type spu2 s) (type (unsigned-byte 32) samples))
  (dotimes (c 2)
    (let ((b (if (= c 0) (spu2-voices0 s) (spu2-voices1 s))) (base (* c #x200)))
      (declare (type (unsigned-byte 32) base))
      (dotimes (v 24)
        (let ((step (min (spu2-reg s (+ base (* 8 v) 2)) #x4000)))
          (declare (type (unsigned-byte 32) step))
          (when (> step 0)
            (let* ((a (aref (spuv-addr b) v))
                   (rep (aref (spuv-repeat b) v))
                   (total (wrap 64 (+ (aref (spuv-counter b) v) (wrap 64 (* samples step)))))
                   (nblocks (wrap 32 (floor total 114688))))
              (declare (type (unsigned-byte 32) a rep nblocks) (type (unsigned-byte 64) total))
              (when (> nblocks 0)
                (when (or (< a #x2000) (< rep #x2000) (>= nblocks (ash (- #x100000 a) -3)))
                  (return-from silent-voices-may-hit-cap-p t)))))))))
  nil)

(defun capture-range-zero-p (s cap ncap)
  "true if all 14 capture areas are already zero across NCAP slots starting at CAP"
  (declare (type spu2 s) (type (unsigned-byte 32) cap ncap))
  (let ((ram (spu2-ram s)))
    (dotimes (k ncap)
      (let ((p (logand (+ cap k) #x1FF)))
        (declare (type (unsigned-byte 32) p))
        (when (or (/= (aref ram (+ #x400 p)) 0) (/= (aref ram (+ #x600 p)) 0)
                  (/= (aref ram (+ #x800 p)) 0) (/= (aref ram (+ #xA00 p)) 0)
                  (/= (aref ram (+ #xC00 p)) 0) (/= (aref ram (+ #xE00 p)) 0)
                  (/= (aref ram (+ #x1000 p)) 0) (/= (aref ram (+ #x1200 p)) 0)
                  (/= (aref ram (+ #x1400 p)) 0) (/= (aref ram (+ #x1600 p)) 0)
                  (/= (aref ram (+ #x1800 p)) 0) (/= (aref ram (+ #x1A00 p)) 0)
                  (/= (aref ram (+ #x1C00 p)) 0) (/= (aref ram (+ #x1E00 p)) 0))
          (return-from capture-range-zero-p nil)))))
  t)

;;; BY HAND (#4605): a silent voice's pitch and blocks over many samples at once, with NOISE-ADVANCE-N and VOICE-TO-IRQA.
;;; Wanted: the closed form derived from the voice's lines.
(defun voice-advance-silent-n (s core b v samples)
  "exact closed-form hardware advance of a silent voice (env 0, phase 0 or 4, out[v-1]=0) by SAMPLES"
  (declare (type spu2 s) (type (unsigned-byte 32) core samples) (type spu-voices b) (type (unsigned-byte 8) v))
  (setf (aref (spuv-out b) v) 0)
  (let ((step (min (spu2-reg s (+ (* core #x200) (* 8 v) 2)) #x4000)))
    (declare (type (unsigned-byte 32) step))
    (when (= step 0)
      (when (= (aref (spuv-phase b) v) 4)
        (setf (aref (spuv-phase b) v) 0))
      (return-from voice-advance-silent-n nil))
    (let* ((total (wrap 64 (+ (aref (spuv-counter b) v) (wrap 64 (* samples step)))))
           (nb (wrap 32 (floor total 114688)))
           (rem (wrap 32 (- total (wrap 64 (* nb 114688))))))
      (declare (type (unsigned-byte 64) total) (type (unsigned-byte 32) nb rem))
      (setf (aref (spuv-counter b) v) rem)
      (when (= nb 0)
        (when (= (aref (spuv-phase b) v) 4)
          (setf (aref (spuv-phase b) v) 0))
        (return-from voice-advance-silent-n nil))
      (let ((last-no-rep 0) (vbit (wrap 32 (ash 1 (logand v 31)))))
        (declare (type (unsigned-byte 8) last-no-rep) (type (unsigned-byte 32) vbit))
        (loop while (> nb 0) do
          (let ((fl (aref (spuv-flags b) v))
                (a (aref (spuv-addr b) v))
                (rep (aref (spuv-repeat b) v)))
            (declare (type (unsigned-byte 32) fl a rep))
            (if (logbitp 0 fl)
                (progn
                  (setf (spuv-endx b) (logior (spuv-endx b) vbit))
                  (setq last-no-rep (if (logbitp 1 fl) 0 1))
                  (setf (aref (spuv-addr b) v) rep)
                  (voice-block-silent s b v)
                  (setq nb (- nb 1))
                  ;; Self-looping block: all remaining crossings hit the exact same block/flags/repeat
                  (when (and (> nb 0) (= rep a)
                             (= (aref (spuv-flags b) v) fl)
                             (= (aref (spuv-repeat b) v) rep))
                    (return)))
                (progn
                  (setq last-no-rep 0)
                  (setf (aref (spuv-addr b) v) (logand (+ a 8) #xFFFFF))
                  (voice-block-silent s b v)
                  (setq nb (- nb 1))))))
        ;; phase stays 4 iff the last crossing happened on the final sample with loop-end & no repeat
        (setf (aref (spuv-phase b) v) (if (and (= last-no-rep 1) (< rem step)) 4 0)))))
  nil)

(defun noise-advance-n (b attr samples)
  "advance bank B's noise generator by SAMPLES (exact match to SAMPLES calls of SPUV-NOISE-STEP)"
  (declare (type spu-voices b) (type (unsigned-byte 32) attr samples))
  (let* ((nshift (bit-field attr 10 4))
         (nstep (+ 4 (bit-field attr 8 2)))
         (rem samples))
    (declare (type (unsigned-byte 32) nshift nstep rem))
    (loop while (> rem 0) do
      (let ((tm (sext 32 (spuv-noise-timer b))))
        (declare (type (signed-byte 32) tm))
        (if (>= tm (wrap 32 nstep))
            (let ((skip (min rem (floor (wrap 32 tm) nstep))))
              (declare (type (unsigned-byte 32) skip))
              (setf (spuv-noise-timer b) (wrap 32 (- tm (wrap 32 (* skip nstep)))))
              (setq rem (- rem skip)))
            (progn
              (spuv-noise-step b nshift nstep)
              (setq rem (- rem 1)))))))
  nil)

(defun spu2-advance-silent (s samples)
  "exact closed-form advance when AutoDMA is idle and all 48 voices are silent (zero envelope)"
  (declare (type spu2 s) (type (unsigned-byte 32) samples))
  (let* ((cap (spu2-cap s)) (ncap (min samples 512)) (ram (spu2-ram s))
         (out-n (spu2-out-n s)) (nout (min samples (- 256 out-n))) (out (spu2-out s)))
    (declare (type (unsigned-byte 32) cap ncap out-n nout))
    (capture-touch s cap samples)
    (dotimes (k ncap)
      (let ((p (logand (+ cap k) #x1FF)))
        (declare (type (unsigned-byte 32) p))
        (setf (aref ram (+ #x400 p)) 0 (aref ram (+ #x600 p)) 0
              (aref ram (+ #x800 p)) 0 (aref ram (+ #xA00 p)) 0
              (aref ram (+ #xC00 p)) 0 (aref ram (+ #xE00 p)) 0
              (aref ram (+ #x1000 p)) 0 (aref ram (+ #x1200 p)) 0
              (aref ram (+ #x1400 p)) 0 (aref ram (+ #x1600 p)) 0
              (aref ram (+ #x1800 p)) 0 (aref ram (+ #x1A00 p)) 0
              (aref ram (+ #x1C00 p)) 0 (aref ram (+ #x1E00 p)) 0)))
    (setf (spu2-cap s) (logand (+ cap samples) #x1FF)
          (spu2-mixl s) 0 (spu2-mixr s) 0 (spu2-wetl s) 0 (spu2-wetr s) 0
          (spu2-inl s) 0 (spu2-inr s) 0)
    (dotimes (k nout)
      (let ((i (* 2 (+ out-n k))))
        (setf (aref out i) 0 (aref out (+ i 1)) 0)))
    (setf (spu2-out-n s) (+ out-n nout))
    (noise-advance-n (spu2-voices0 s) (spu2-reg s +r-attr+) samples)
    (noise-advance-n (spu2-voices1 s) (spu2-reg s (+ #x200 +r-attr+)) samples)
    (let ((b0 (spu2-voices0 s)) (b1 (spu2-voices1 s)))
      (dotimes (v 24) (voice-advance-silent-n s 0 b0 v samples))
      (dotimes (v 24) (voice-advance-silent-n s 1 b1 v samples))))
  nil)

(defun spu2-batch-safe-p (s)
  "true when no voice on either core can read capture RAM (#x400..#x1FFF) or active AutoDMA RAM (#x2000..#x27FF) during a 32-sample batch"
  (declare (type spu2 s))
  (let ((hi (if (or (/= (aref (spu2-left s) 0) 0) (/= (aref (spu2-left s) 1) 0)
                    (/= (aref (spu2-pending s) 0) 0) (/= (aref (spu2-pending s) 1) 0))
                #x2800 #x2000)))
    (declare (type (unsigned-byte 32) hi))
    (dotimes (c 2)
      (let* ((b (if (= c 0) (spu2-voices0 s) (spu2-voices1 s)))
             (base (* c #x200))
             (addrs (spuv-addr b))
             (reps (spuv-repeat b)))
        (declare (type (unsigned-byte 32) base))
        (dotimes (v 24)
          (when (/= (spu2-reg s (+ base (* 8 v) 2)) 0)
            (let ((a (aref addrs v)) (r (aref reps v)))
              (declare (type (unsigned-byte 32) a r))
              (when (or (< a hi) (>= a #xFFFD0)
                        (< r hi) (>= r #xFFFD0))
                (return-from spu2-batch-safe-p nil))))))))
  t)

(defun spu2-batch-voice-steady (s b base v pitch env is-dl is-dr is-wl is-wr)
  "fast path for a steady-sustain ADPCM voice (ph=3, env>0, s-sh=31, s-st=3, no noise/PMON/capture)"
  (declare (type spu2 s) (type spu-voices b) (type (unsigned-byte 32) base)
           (type (unsigned-byte 8) v) (type (unsigned-byte 16) pitch) (type (signed-byte 32) env))
  (let* ((vl (spu-volume-level (spu2-reg s (+ base (* 8 v)))))
         (vr (spu-volume-level (spu2-reg s (+ base (* 8 v) 1))))
         (pc (aref (spuv-counter b) v))
         (step (min pitch #x4000))
         (buf (spuv-buf b))
         (buf-base (* 32 v))
         (dry-l (spu2-b-dry-l s))
         (dry-r (spu2-b-dry-r s))
         (wet-l (spu2-b-wet-l s))
         (wet-r (spu2-b-wet-r s))
         (ph 3)
         (last-out 0))
    (declare (type (signed-byte 32) vl vr last-out)
             (type (unsigned-byte 32) pc step buf-base)
             (type (unsigned-byte 8) ph))
    (if (< (+ pc (* +spu2-batch+ step)) #x1C000)
        ;; Zero block crossings in all 32 samples: tight Gaussian + mix loop
        (if (and is-dl is-dr (not is-wl) (not is-wr))
            (dotimes (k +spu2-batch+)
              (let* ((i (ash pc -12))
                     (g (bit-field pc 4 8))
                     (o (+ buf-base i))
                     (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                               (aref buf (+ o 2)) (aref buf (+ o 3)))))
                     (out (ash (* raw env) -15))
                     (dl (ash (* out vl) -15))
                     (dr (ash (* out vr) -15)))
                (declare (type (unsigned-byte 32) i g o) (type (signed-byte 32) raw out dl dr))
                (setq last-out out pc (+ pc step))
                (setf (aref dry-l k) (+ (aref dry-l k) dl)
                      (aref dry-r k) (+ (aref dry-r k) dr))))
            (dotimes (k +spu2-batch+)
              (let* ((i (ash pc -12))
                     (g (bit-field pc 4 8))
                     (o (+ buf-base i))
                     (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                               (aref buf (+ o 2)) (aref buf (+ o 3)))))
                     (out (ash (* raw env) -15))
                     (dl (ash (* out vl) -15))
                     (dr (ash (* out vr) -15)))
                (declare (type (unsigned-byte 32) i g o) (type (signed-byte 32) raw out dl dr))
                (setq last-out out pc (+ pc step))
                (when is-dl (setf (aref dry-l k) (+ (aref dry-l k) dl)))
                (when is-dr (setf (aref dry-r k) (+ (aref dry-r k) dr)))
                (when is-wl (setf (aref wet-l k) (+ (aref wet-l k) dl)))
                (when is-wr (setf (aref wet-r k) (+ (aref wet-r k) dr))))))
        ;; Block crossing(s) during batch, steady sustain (handles Loop End without Repeat)
        (dotimes (k +spu2-batch+)
          (let ((quiet (and (= env 0) (or (= ph 0) (= ph 4))))
                (out 0))
            (declare (type (signed-byte 32) out))
            (if quiet
                (when (= ph 4) (setq ph 0))
                (let* ((i (min 27 (ash pc -12)))
                       (g (bit-field pc 4 8))
                       (o (+ buf-base i))
                       (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                                 (aref buf (+ o 2)) (aref buf (+ o 3))))))
                  (declare (type (unsigned-byte 32) i g o) (type (signed-byte 32) raw))
                  (setq out (ash (* raw env) -15))
                  (when (/= out 0)
                    (when (or is-dl is-wl)
                      (let ((dl (ash (* out vl) -15)))
                        (declare (type (signed-byte 32) dl))
                        (when is-dl (setf (aref dry-l k) (+ (aref dry-l k) dl)))
                        (when is-wl (setf (aref wet-l k) (+ (aref wet-l k) dl)))))
                    (when (or is-dr is-wr)
                      (let ((dr (ash (* out vr) -15)))
                        (declare (type (signed-byte 32) dr))
                        (when is-dr (setf (aref dry-r k) (+ (aref dry-r k) dr)))
                        (when is-wr (setf (aref wet-r k) (+ (aref wet-r k) dr))))))))
            (setq last-out out pc (+ pc step))
            (loop while (>= pc #x1C000) do
              (setq pc (- pc #x1C000))
              (setf (aref (spuv-phase b) v) ph
                    (aref (spuv-env b) v) env)
              (spuv-next-address b v 8 #xFFFFF)
              (setq ph (aref (spuv-phase b) v)
                    env (aref (spuv-env b) v))
              (if quiet (voice-block-silent s b v) (voice-block-fast s b v))))))
    (setf (aref (spuv-phase b) v) ph
          (aref (spuv-env b) v) env
          (aref (spuv-counter b) v) pc
          (aref (spuv-out b) v) last-out))
  nil)

(defun spu2-batch-voice (s b base v pmon non vmixl vmixr vmixel vmixer)
  "run voice V of bank B for +SPU2-BATCH+ (32) samples into the batch dry/wet/capture/PMON buffers"
  (declare (type spu2 s) (type spu-voices b) (type (unsigned-byte 32) base pmon non vmixl vmixr vmixel vmixer)
           (type (unsigned-byte 8) v))
  (let* ((pitch (spu2-reg s (+ base (* 8 v) 2)))
         (ph (aref (spuv-phase b) v))
         (env (aref (spuv-env b) v))
         (is-mod (if (and (> v 0) (logbitp v pmon)) 1 0))
         (need-prev (and (< v 23) (logbitp (+ v 1) pmon)))
         (prev (spu2-b-prev s))
         (cap1 (spu2-b-cap1 s))
         (cap3 (spu2-b-cap3 s)))
    (declare (type (unsigned-byte 16) pitch) (type (unsigned-byte 8) ph is-mod) (type (signed-byte 32) env))
    (cond
      ;; Silent at batch start (env=0, phase 0 or 4): stays silent for the entire batch
      ((and (= env 0) (or (= ph 0) (= ph 4)))
       (when (= v 1) (dotimes (k +spu2-batch+) (setf (aref cap1 k) 0)))
       (when (= v 3) (dotimes (k +spu2-batch+) (setf (aref cap3 k) 0)))
       (setf (aref (spuv-out b) v) 0)
       (cond
         ((= pitch 0)
          (when need-prev (dotimes (k +spu2-batch+) (setf (aref prev k) 0)))
          (when (= ph 4) (setf (aref (spuv-phase b) v) 0)))
         ((= is-mod 0)
          (when need-prev (dotimes (k +spu2-batch+) (setf (aref prev k) 0)))
          (let ((step (min pitch #x4000))
                (pc (aref (spuv-counter b) v)))
            (declare (type (unsigned-byte 32) step pc))
            (if (< (+ pc (* +spu2-batch+ step)) #x1C000)
                (progn
                  (setf (aref (spuv-counter b) v) (+ pc (* +spu2-batch+ step)))
                  (when (= ph 4) (setf (aref (spuv-phase b) v) 0)))
                (progn
                  (dotimes (k +spu2-batch+)
                    (when (= ph 4) (setq ph 0))
                    (setq pc (+ pc step))
                    (loop while (>= pc #x1C000) do
                      (setq pc (- pc #x1C000))
                      (setf (aref (spuv-phase b) v) ph)
                      (spuv-next-address b v 8 #xFFFFF)
                      (setq ph (aref (spuv-phase b) v))
                      (voice-block-silent s b v)))
                  (setf (aref (spuv-phase b) v) ph
                        (aref (spuv-counter b) v) pc)))))
         (t
          (let ((pc (aref (spuv-counter b) v))
                (spitch (sext 16 pitch)))
            (declare (type (unsigned-byte 32) pc) (type (signed-byte 32) spitch))
            (dotimes (k +spu2-batch+)
              (when (= ph 4) (setq ph 0))
              (let ((pitched (logand (ash (* spitch (+ (aref prev k) #x8000)) -15) #xFFFF)))
                (declare (type (unsigned-byte 32) pitched))
                (when need-prev (setf (aref prev k) 0))
                (when (/= pitched 0)
                  (setq pc (+ pc (min pitched #x4000)))
                  (loop while (>= pc #x1C000) do
                    (setq pc (- pc #x1C000))
                    (setf (aref (spuv-phase b) v) ph)
                    (spuv-next-address b v 8 #xFFFFF)
                    (setq ph (aref (spuv-phase b) v))
                    (voice-block-silent s b v)))))
            (setf (aref (spuv-phase b) v) ph
                  (aref (spuv-counter b) v) pc)))))
      ;; Fast path: steady sustain ADPCM voice (ph=3, env>0, s-sh=31, s-st=3, no noise/PMON/capture)
      ((and (= ph 3) (> env 0) (/= pitch 0)
            (= is-mod 0) (not need-prev) (/= v 1) (/= v 3)
            (= (bit-at non v) 0)
            (= (bit-field (spu2-reg s (+ base (* 8 v) 4)) 8 5) 31)
            (= (bit-field (spu2-reg s (+ base (* 8 v) 4)) 6 2) 3))
       (spu2-batch-voice-steady s b base v pitch env
                                (logbitp v vmixl) (logbitp v vmixr)
                                (logbitp v vmixel) (logbitp v vmixer)))
      ;; Active voice: hoist registers, volumes, ADSR bitfields, and loop-carried voice state
      (t
       (let* ((adsr1 (spu2-reg s (+ base (* 8 v) 3)))
              (adsr2 (spu2-reg s (+ base (* 8 v) 4)))
              (vl (spu-volume-level (spu2-reg s (+ base (* 8 v)))))
              (vr (spu-volume-level (spu2-reg s (+ base (* 8 v) 1))))
              (is-noise (bit-at non v))
              (is-dl (logbitp v vmixl))
              (is-dr (logbitp v vmixr))
              (is-wl (logbitp v vmixel))
              (is-wr (logbitp v vmixer))
              (ctr (aref (spuv-envctr b) v))
              (pc (aref (spuv-counter b) v))
              (buf (spuv-buf b))
              (buf-base (* 32 v))
              (spitch (sext 16 pitch))
              (pitch-step (min pitch #x4000))
              (sustain-lvl (* (+ (logand adsr1 15) 1) #x800))
              (a-exp (bit-at adsr1 15))
              (a-sh (bit-field adsr1 10 5))
              (a-st (bit-field adsr1 8 2))
              (d-sh (bit-field adsr1 4 4))
              (s-exp (bit-at adsr2 15))
              (s-dec (bit-at adsr2 14))
              (s-sh (bit-field adsr2 8 5))
              (s-st (bit-field adsr2 6 2))
              (r-exp (bit-at adsr2 5))
              (r-sh (bit-field adsr2 0 5))
              (dry-l (spu2-b-dry-l s))
              (dry-r (spu2-b-dry-r s))
              (wet-l (spu2-b-wet-l s))
              (wet-r (spu2-b-wet-r s))
              (noise-b (spu2-b-noise s))
              (last-out 0))
         (declare (type (unsigned-byte 16) adsr1 adsr2)
                  (type (signed-byte 32) vl vr spitch sustain-lvl last-out)
                  (type (unsigned-byte 32) is-noise ctr pc buf-base pitch-step
                            a-exp a-sh a-st d-sh s-exp s-dec s-sh s-st r-exp r-sh))
         (dotimes (k +spu2-batch+)
           (let ((quiet (and (= env 0) (or (= ph 0) (= ph 4))))
                 (out 0))
             (declare (type (signed-byte 32) out))
             (if quiet
                 (when (= ph 4) (setq ph 0))
                 (let ((raw (if (= is-noise 1)
                                (clamp16 (aref noise-b k))
                                (let* ((i (min 27 (ash pc -12)))
                                       (g (bit-field pc 4 8))
                                       (o (+ buf-base i)))
                                  (declare (type (unsigned-byte 32) i g o))
                                  (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                                       (aref buf (+ o 2)) (aref buf (+ o 3))))))))
                   (declare (type (signed-byte 32) raw))
                   (setq out (ash (* raw env) -15))
                   (when (/= out 0)
                     (when (or is-dl is-wl)
                       (let ((dl (ash (* out vl) -15)))
                         (declare (type (signed-byte 32) dl))
                         (when is-dl (setf (aref dry-l k) (+ (aref dry-l k) dl)))
                         (when is-wl (setf (aref wet-l k) (+ (aref wet-l k) dl)))))
                     (when (or is-dr is-wr)
                       (let ((dr (ash (* out vr) -15)))
                         (declare (type (signed-byte 32) dr))
                         (when is-dr (setf (aref dry-r k) (+ (aref dry-r k) dr)))
                         (when is-wr (setf (aref wet-r k) (+ (aref wet-r k) dr))))))))
             (setq last-out out)
             (let ((pitched (if (and (= is-mod 1) (/= pitch 0))
                                (logand (ash (* spitch (+ (aref prev k) #x8000)) -15) #xFFFF)
                                pitch)))
               (declare (type (unsigned-byte 32) pitched))
               (when need-prev (setf (aref prev k) out))
               (when (= v 1) (setf (aref cap1 k) out))
               (when (= v 3) (setf (aref cap3 k) out))
               (unless quiet
                 (case ph
                   (1 (env-move env ctr a-exp 0 a-sh a-st)
                      (when (>= env #x7FFF) (setq ph 2 ctr 0)))
                   (2 (env-move env ctr 1 1 d-sh 0)
                      (when (<= env sustain-lvl) (setq ph 3 ctr 0)))
                   (3 (unless (and (= s-sh 31) (= s-st 3))
                        (env-move env ctr s-exp s-dec s-sh s-st)))
                   (4 (env-move env ctr r-exp 1 r-sh 0)
                      (when (<= env 0) (setq ph 0 env 0)))))
               (when (/= pitched 0)
                 (setq pc (+ pc (if (= is-mod 0) pitch-step (min pitched #x4000))))
                 (loop while (>= pc #x1C000) do
                   (setq pc (- pc #x1C000))
                   (setf (aref (spuv-phase b) v) ph
                         (aref (spuv-env b) v) env)
                   (spuv-next-address b v 8 #xFFFFF)
                   (setq ph (aref (spuv-phase b) v)
                         env (aref (spuv-env b) v))
                   (if quiet (voice-block-silent s b v) (voice-block-fast s b v)))))))
         (setf (aref (spuv-phase b) v) ph
               (aref (spuv-env b) v) env
               (aref (spuv-envctr b) v) ctr
               (aref (spuv-counter b) v) pc
               (aref (spuv-out b) v) last-out)))))
  nil)

(defun spu2-batch-core-voices (s core b)
  "run all 24 voices of CORE (bank B) for +SPU2-BATCH+ (32) samples with hoisted registers and noise fast path"
  (declare (type spu2 s) (type (unsigned-byte 32) core) (type spu-voices b))
  (let* ((base (* core #x200))
         (attr (spu2-reg s (+ base +r-attr+)))
         (pmon (logior (spu2-reg s (+ base +r-pmon+)) (ash (spu2-reg s (+ base +r-pmon+ 1)) 16)))
         (non (logior (spu2-reg s (+ base +r-non+)) (ash (spu2-reg s (+ base +r-non+ 1)) 16)))
         (vmixl (logior (spu2-reg s (+ base +r-vmixl+)) (ash (spu2-reg s (+ base +r-vmixl+ 1)) 16)))
         (vmixr (logior (spu2-reg s (+ base +r-vmixr+)) (ash (spu2-reg s (+ base +r-vmixr+ 1)) 16)))
         (vmixel (logior (spu2-reg s (+ base +r-vmixel+)) (ash (spu2-reg s (+ base +r-vmixel+ 1)) 16)))
         (vmixer (logior (spu2-reg s (+ base +r-vmixer+)) (ash (spu2-reg s (+ base +r-vmixer+ 1)) 16)))
         (nshift (bit-field attr 10 4))
         (nstep (+ 4 (bit-field attr 8 2)))
         (noise-b (spu2-b-noise s))
         (dry-l (spu2-b-dry-l s))
         (dry-r (spu2-b-dry-r s))
         (wet-l (spu2-b-wet-l s))
         (wet-r (spu2-b-wet-r s)))
    (declare (type (unsigned-byte 32) base attr pmon non vmixl vmixr vmixel vmixer nshift nstep))
    (let ((nt (- (sext 32 (spuv-noise-timer b)) (* +spu2-batch+ nstep))))
      (declare (type (signed-byte 32) nt))
      (if (>= nt 0)
          (progn
            (setf (spuv-noise-timer b) (wrap 32 nt))
            (when (/= non 0)
              (let ((nv (spuv-noise b)))
                (declare (type (signed-byte 32) nv))
                (dotimes (k +spu2-batch+) (setf (aref noise-b k) nv)))))
          (dotimes (k +spu2-batch+)
            (spuv-noise-step b nshift nstep)
            (setf (aref noise-b k) (spuv-noise b)))))
    (dotimes (k +spu2-batch+)
      (setf (aref dry-l k) 0 (aref dry-r k) 0
            (aref wet-l k) 0 (aref wet-r k) 0))
    (dotimes (v 24)
      (spu2-batch-voice s b base v pmon non vmixl vmixr vmixel vmixer)))
  nil)

(defun spu2-batch-finish-core0 (s cap0)
  "core 0 capture, AutoDMA input, MMIX/MVOL, and core 1 external input for a 32-sample batch"
  (declare (type spu2 s) (type (unsigned-byte 32) cap0))
  (let* ((mmix (spu2-reg s +r-mmix+))
         (m-vl (logbitp 11 mmix))
         (m-vr (logbitp 10 mmix))
         (m-il (logbitp 7 mmix))
         (m-ir (logbitp 6 mmix))
         (mvol-l (spu-volume-level (spu2-reg s +r-mvol+)))
         (mvol-r (spu-volume-level (spu2-reg s (+ +r-mvol+ 1))))
         (bvol-l (sext 16 (spu2-reg s (+ +r-mvol+ 6))))
         (bvol-r (sext 16 (spu2-reg s (+ +r-mvol+ 7))))
         (avol1-l (sext 16 (spu2-reg s (+ +r-mvol+ #x14 4))))
         (avol1-r (sext 16 (spu2-reg s (+ +r-mvol+ #x14 5))))
         (adma-on (/= (aref (spu2-left s) 0) 0))
         (ram (spu2-ram s))
         (dry-l (spu2-b-dry-l s))
         (dry-r (spu2-b-dry-r s))
         (wet-l (spu2-b-wet-l s))
         (wet-r (spu2-b-wet-r s))
         (cap1 (spu2-b-cap1 s))
         (cap3 (spu2-b-cap3 s))
         (ext-l (spu2-b-ext-l s))
         (ext-r (spu2-b-ext-r s))
         (cap cap0))
    (declare (type (unsigned-byte 32) mmix cap)
             (type (signed-byte 32) mvol-l mvol-r bvol-l bvol-r avol1-l avol1-r))
    (dotimes (k +spu2-batch+)
      (let ((dl (clamp16 (aref dry-l k)))
            (dr (clamp16 (aref dry-r k)))
            (wl (clamp16 (aref wet-l k)))
            (wr (clamp16 (aref wet-r k)))
            (inl 0)
            (inr 0))
        (declare (type (signed-byte 32) dl dr wl wr inl inr))
        (setf (aref ram (+ #x400 cap)) (logand (aref cap1 k) #xFFFF)
              (aref ram (+ #x600 cap)) (logand (aref cap3 k) #xFFFF)
              (aref ram (+ #x1000 cap)) (logand dl #xFFFF)
              (aref ram (+ #x1200 cap)) (logand dr #xFFFF)
              (aref ram (+ #x1400 cap)) (logand wl #xFFFF)
              (aref ram (+ #x1600 cap)) (logand wr #xFFFF))
        (when adma-on
          (let ((left (aref (spu2-left s) 0)))
            (declare (type (unsigned-byte 32) left))
            (when (> left 0)
              (let ((a (+ #x2000 (* (aref (spu2-play s) 0) #x100) (- 256 left))))
                (declare (type (unsigned-byte 32) a))
                (touch s a)
                (touch s (+ a #x200))
                (setq inl (ash (* (sext 16 (aref ram a)) bvol-l) -15)
                      inr (ash (* (sext 16 (aref ram (+ a #x200))) bvol-r) -15)))
              (adma-sample s 0))))
        (let* ((sum-l (+ (if m-vl dl 0) (if m-il inl 0)))
               (sum-r (+ (if m-vr dr 0) (if m-ir inr 0)))
               (out-l (ash (* (clamp16 sum-l) mvol-l) -15))
               (out-r (ash (* (clamp16 sum-r) mvol-r) -15)))
          (declare (type (signed-byte 32) sum-l sum-r out-l out-r))
          (setf (aref ram (+ #x800 cap)) (logand out-l #xFFFF)
                (aref ram (+ #xA00 cap)) (logand out-r #xFFFF)
                (aref ext-l k) (ash (* out-l avol1-l) -15)
                (aref ext-r k) (ash (* out-r avol1-r) -15)))
        (setq cap (logand (+ cap 1) #x1FF)))))
  nil)

(defun spu2-batch-finish-core1 (s cap0)
  "core 1 capture, AutoDMA input, external input, MMIX/MVOL, and SPU2-OUT for a 32-sample batch"
  (declare (type spu2 s) (type (unsigned-byte 32) cap0))
  (let* ((mmix (spu2-reg s (+ #x200 +r-mmix+)))
         (m-vl (logbitp 11 mmix))
         (m-vr (logbitp 10 mmix))
         (m-il (logbitp 7 mmix))
         (m-ir (logbitp 6 mmix))
         (m-el (logbitp 3 mmix))
         (m-er (logbitp 2 mmix))
         (mvol-l (spu-volume-level (spu2-reg s (+ +r-mvol+ #x14))))
         (mvol-r (spu-volume-level (spu2-reg s (+ +r-mvol+ #x14 1))))
         (bvol-l (sext 16 (spu2-reg s (+ +r-mvol+ #x14 6))))
         (bvol-r (sext 16 (spu2-reg s (+ +r-mvol+ #x14 7))))
         (adma-on (/= (aref (spu2-left s) 1) 0))
         (ram (spu2-ram s))
         (out (spu2-out s))
         (out-n (spu2-out-n s))
         (dry-l (spu2-b-dry-l s))
         (dry-r (spu2-b-dry-r s))
         (wet-l (spu2-b-wet-l s))
         (wet-r (spu2-b-wet-r s))
         (cap1 (spu2-b-cap1 s))
         (cap3 (spu2-b-cap3 s))
         (ext-l (spu2-b-ext-l s))
         (ext-r (spu2-b-ext-r s))
         (cap cap0)
         (last-dl 0) (last-dr 0) (last-wl 0) (last-wr 0) (last-il 0) (last-ir 0))
    (declare (type (unsigned-byte 32) mmix out-n cap)
             (type (signed-byte 32) mvol-l mvol-r bvol-l bvol-r
                       last-dl last-dr last-wl last-wr last-il last-ir))
    (dotimes (k +spu2-batch+)
      (let ((dl (clamp16 (aref dry-l k)))
            (dr (clamp16 (aref dry-r k)))
            (wl (clamp16 (aref wet-l k)))
            (wr (clamp16 (aref wet-r k)))
            (inl 0)
            (inr 0))
        (declare (type (signed-byte 32) dl dr wl wr inl inr))
        (setf (aref ram (+ #xC00 cap)) (logand (aref cap1 k) #xFFFF)
              (aref ram (+ #xE00 cap)) (logand (aref cap3 k) #xFFFF)
              (aref ram (+ #x1800 cap)) (logand dl #xFFFF)
              (aref ram (+ #x1A00 cap)) (logand dr #xFFFF)
              (aref ram (+ #x1C00 cap)) (logand wl #xFFFF)
              (aref ram (+ #x1E00 cap)) (logand wr #xFFFF))
        (when adma-on
          (let ((left (aref (spu2-left s) 1)))
            (declare (type (unsigned-byte 32) left))
            (when (> left 0)
              (let ((a (+ #x2400 (* (aref (spu2-play s) 1) #x100) (- 256 left))))
                (declare (type (unsigned-byte 32) a))
                (touch s a)
                (touch s (+ a #x200))
                (setq inl (ash (* (sext 16 (aref ram a)) bvol-l) -15)
                      inr (ash (* (sext 16 (aref ram (+ a #x200))) bvol-r) -15)))
              (adma-sample s 1))))
        (let* ((sum-l (+ (if m-vl dl 0) (if m-il inl 0) (if m-el (aref ext-l k) 0)))
               (sum-r (+ (if m-vr dr 0) (if m-ir inr 0) (if m-er (aref ext-r k) 0)))
               (out-l (ash (* (clamp16 sum-l) mvol-l) -15))
               (out-r (ash (* (clamp16 sum-r) mvol-r) -15)))
          (declare (type (signed-byte 32) sum-l sum-r out-l out-r))
          (when (< out-n 256)
            (setf (aref out (* 2 out-n)) (clamp16 out-l)
                  (aref out (+ (* 2 out-n) 1)) (clamp16 out-r))
            (setq out-n (+ out-n 1))))
        (setq last-dl dl last-dr dr last-wl wl last-wr wr last-il inl last-ir inr
              cap (logand (+ cap 1) #x1FF))))
    (setf (spu2-out-n s) out-n (spu2-cap s) cap
          (spu2-mixl s) last-dl (spu2-mixr s) last-dr
          (spu2-wetl s) last-wl (spu2-wetr s) last-wr
          (spu2-inl s) last-il (spu2-inr s) last-ir))
  nil)

(defun spu2-batch-run (s)
  "one 32-sample batch of both SPU2 cores with hoisted state and voice-outer mixing; bit-exact with 32 calls to SPU2-SAMPLE + ADMA-SAMPLE"
  (declare (type spu2 s))
  (unless (spu2-batch-safe-p s)
    (dotimes (k +spu2-batch+)
      (spu2-sample s)
      (dotimes (c 2) (adma-sample s c)))
    (return-from spu2-batch-run nil))
  (let ((cap0 (spu2-cap s)))
    (declare (type (unsigned-byte 32) cap0))
    (capture-touch s cap0 +spu2-batch+)
    (spu2-batch-core-voices s 0 (spu2-voices0 s))
    (spu2-batch-finish-core0 s cap0)
    (spu2-batch-core-voices s 1 (spu2-voices1 s))
    (spu2-batch-finish-core1 s cap0))
  nil)

(defun spu2-advance (s samples)
  "SAMPLES of the SPU2's time (48 kHz), each: the voices and the mix, a frame of SPU2-OUT, then AutoDMA's halves"
  (declare (type spu2 s) (type (unsigned-byte 32) samples))
  (when (= samples 0) (return-from spu2-advance nil))
  (when (and (> samples 1) (all-silent-p s)
             (or (not (silent-voices-may-hit-cap-p s samples))
                 (capture-range-zero-p s (spu2-cap s) (min samples 512))))
    (spu2-advance-silent s samples)
    (return-from spu2-advance nil))
  (let ((rem samples))
    (declare (type (unsigned-byte 32) rem))
    (loop while (>= rem +spu2-batch+) do
      (spu2-batch-run s)
      (setq rem (- rem +spu2-batch+)))
    (dotimes (k rem)
      (spu2-sample s)
      (dotimes (c 2) (adma-sample s c))))
  nil)

(defun voice-to-irqa (s vc b v pmon iq limit active-any)
  "exact samples (< LIMIT) until voice V of core VC touches IRQA IQ, or +SPU2-NEVER+ if not before LIMIT"
  (declare (type spu2 s) (type (unsigned-byte 32) vc pmon iq limit) (type spu-voices b)
           (type (unsigned-byte 8) v))
  ;; Pitch-modulated by an active voice: step can be up to #x4000, so sound lower bound is time to next block
  (when (and (> v 0) (logbitp v pmon) (not (voice-silent-p b (- v 1))))
    (let ((dt (floor (+ (- 114688 (aref (spuv-counter b) v)) #x3FFF) #x4000)))
      (declare (type (unsigned-byte 32) dt))
      (return-from voice-to-irqa (if (< dt limit) (max 1 dt) +spu2-never+))))
  (let ((step (min (spu2-reg s (+ (* vc #x200) (* 8 v) 2)) #x4000)))
    (declare (type (unsigned-byte 32) step))
    (when (= step 0) (return-from voice-to-irqa +spu2-never+))
    (let ((a (aref (spuv-addr b) v)) (rep (aref (spuv-repeat b) v))
          (fl (aref (spuv-flags b) v)) (ctr (aref (spuv-counter b) v))
          (ram (spu2-ram s)) (t-acc 0) (steps 0)
          (jumps 0) (jpow 1) (ja 0) (jr 0) (jf 0))
      (declare (type (unsigned-byte 32) a rep fl ctr t-acc steps jumps jpow ja jr jf))
      (loop while (< t-acc limit) do
        (let* ((dt (floor (+ (- 114688 ctr) (- step 1)) step))
               (t-next (+ t-acc dt)))
          (declare (type (unsigned-byte 32) dt t-next))
          (when (>= t-next limit) (return-from voice-to-irqa +spu2-never+))
          (setq ctr (wrap 32 (- (wrap 32 (+ ctr (wrap 32 (* dt step)))) 114688)) t-acc t-next)
          (let ((next-a (if (logbitp 0 fl) rep (logand (+ a 8) #xFFFFF))))
            (declare (type (unsigned-byte 32) next-a))
            ;; Exact IRQA hit on [next-a .. next-a+7]
            (when (< (logand (- iq next-a) #xFFFFF) 8)
              (return-from voice-to-irqa t-acc))
            ;; If a voice reads inside capture RAM that could be modified, stop at this crossing (sound)
            (when (and (>= next-a #x400) (< next-a #x2000)
                       (or active-any (/= (aref ram next-a) 0)))
              (return-from voice-to-irqa t-acc))
            (let* ((nfl (ash (aref ram next-a) -8))
                   (nrep (if (logbitp 2 nfl) next-a rep)))
              (declare (type (unsigned-byte 32) nfl nrep))
              (when (logbitp 0 fl)
                ;; 1-block self-loop or Brent cycle detection on Loop End jumps
                (when (and (= next-a a) (= nfl fl) (= nrep rep))
                  (return-from voice-to-irqa +spu2-never+))
                (when (and (> jumps 0) (= next-a ja) (= nrep jr) (= nfl jf))
                  (return-from voice-to-irqa +spu2-never+))
                (setq jumps (+ jumps 1))
                (when (= jumps jpow)
                  (setq ja next-a jr nrep jf nfl jpow (ash jpow 1))))
              (setq a next-a fl nfl rep nrep steps (+ steps 1))
              (when (>= steps 4096)
                (return-from voice-to-irqa t-acc)))))))
    +spu2-never+))

(defun spu2-to-event (s)
  "exact samples until the machine must bring the SPU2 up to its clock, or +SPU2-NEVER+: the room of SPU2-OUT while
   a voice is on or sound data plays; the samples until a waiting DMA can go on; and the earliest exact sample any
   enabled, unflagged core IRQA can be reached by capture, AutoDMA, or any voice (including keyed-off voices)"
  (declare (type spu2 s))
  (let ((w +spu2-never+) (out-room (max 1 (- 256 (spu2-out-n s)))))
    (declare (type (unsigned-byte 32) w out-room))
    (dotimes (c 2)
      (when (> (aref (spu2-left s) c) 0)
        (setq w (min w out-room))
        (when (> (aref (spu2-pending s) c) 0) (setq w (min w (aref (spu2-left s) c))))))
    (let ((b0 (spu2-voices0 s)) (b1 (spu2-voices1 s)))
      (dotimes (v 24)
        (unless (and (= (aref (spuv-phase b0) v) 0) (= (aref (spuv-phase b1) v) 0))
          (setq w (min w out-room))
          (return))))
    (let ((irqm (irq-active-mask s)))
      (declare (type (unsigned-byte 32) irqm))
      (when (/= irqm 0)
        (let ((active-any (not (all-silent-p s)))
              (pmon0 (logior (spu2-reg s +r-pmon+) (ash (spu2-reg s (+ +r-pmon+ 1)) 16)))
              (pmon1 (logior (spu2-reg s (+ #x200 +r-pmon+)) (ash (spu2-reg s (+ #x200 +r-pmon+ 1)) 16)))
              (cap (spu2-cap s))
              (b0 (spu2-voices0 s)) (b1 (spu2-voices1 s)))
          (declare (type (unsigned-byte 32) pmon0 pmon1 cap))
          (dotimes (c 2)
            (when (logbitp c irqm)
              (let ((iq (irqa s c)))
                (declare (type (unsigned-byte 32) iq))
                ;; 1. Capture areas (#x400..#x1FFF)
                (when (and (>= iq #x400) (< iq #x2000))
                  (let ((d (+ (logand (- (logand iq #x1FF) cap) #x1FF) 1)))
                    (declare (type (unsigned-byte 32) d))
                    (setq w (min w d))))
                ;; 2. AutoDMA areas (#x2000..#x27FF)
                (when (and (>= iq #x2000) (< iq #x2800))
                  (let* ((k (ldb (byte 1 10) (- iq #x2000)))
                         (left (aref (spu2-left s) k)))
                    (declare (type (unsigned-byte 32) k left))
                    (when (> left 0)
                      (let* ((ph (aref (spu2-play s) k))
                             (ih (ldb (byte 1 8) iq))
                             (ioff (logand iq #xFF))
                             (cur (- 256 left)))
                        (declare (type (unsigned-byte 32) ph ih ioff cur))
                        (cond ((and (= ih ph) (>= ioff cur))
                               (setq w (min w (+ (- ioff cur) 1))))
                              ((> (aref (spu2-pending s) k) 0)
                               (setq w (min w left)))
                              ((and (/= ih ph) (logbitp ih (aref (spu2-filled s) k)))
                               (setq w (min w (+ left ioff 1)))))))))
                ;; 3. All 48 voices across both cores (including keyed-off voices!)
                (when (> w 1)
                  (dotimes (v 24)
                    (let ((d (voice-to-irqa s 0 b0 v pmon0 iq w active-any)))
                      (declare (type (unsigned-byte 32) d))
                      (when (< d w) (setq w d))
                      (when (= w 1) (return)))))
                (when (> w 1)
                  (dotimes (v 24)
                    (let ((d (voice-to-irqa s 1 b1 v pmon1 iq w active-any)))
                      (declare (type (unsigned-byte 32) d))
                      (when (< d w) (setq w d))
                      (when (= w 1) (return)))))))))))
    w))

(defun spu2-take-irq (s)
  "the cores whose interrupt came since the last call, a bit each"
  (declare (type spu2 s))
  (let ((v (spu2-irq s))) (setf (spu2-irq s) 0) v))

(defun spu2-take-dma-ends (s)
  "the cores whose waiting DMA ended since the last call, a bit each"
  (declare (type spu2 s))
  (let ((v (spu2-dma-ends s))) (setf (spu2-dma-ends s) 0) v))
