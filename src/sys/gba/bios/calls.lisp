;;;; calls.lisp - the GBA's own BIOS calls that end at once: ArcTan, the affine sets, the resets, MidiKey2Freq.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The calls the DS's BIOS has too (Div, Sqrt, CpuSet, CpuFastSet,
;;;; BitUnPack, the decompressors and the unfilters) are src/sys/gbads/
;;;; bios.lisp's; bios.lisp here takes each call's number and registers. Each
;;;; call works on the CPU's registers and reads and writes memory through the
;;;; CPU's bus (CPU-READ, CPU-WRITE, bus.lisp), as the BIOS's code does. The
;;;; numbers and arguments are GBATEK's "GBA BIOS Functions" *(unverified)*;
;;;; the behaviours where a game can tell are those the console shows in
;;;; mGBA's test suite, as [SCARLETNX-AGB] bios/bios.c gives them (read for
;;;; facts: that file is MPL-2.0):
;;;;
;;;; - Div (06h) and DivArm (07h, its operands swapped), Sqrt (08h), CpuSet
;;;;   (0Bh), CpuFastSet (0Ch), BitUnPack (10h), LZ77UnComp (11h, 12h),
;;;;   HuffUnComp (13h), RLUnComp (14h, 15h), the difference unfilters
;;;;   (16h-18h; Huffman and the unfilters leave R0 and R1 where their
;;;;   streams ended): src/sys/gbads/bios.lisp. CpuSet, CpuFastSet and
;;;;   BitUnPack do nothing from below EWRAM; a decompression does nothing
;;;;   from an address with none of bits 25-27 (bios.lisp's refusal).
;;;; - ArcTan (09h): of R0, a tangent in 1.14, the BIOS's polynomial in
;;;;   a = -(t * t >> 14): b = (A9h * a >> 14) + 390h, then b = (b * a >> 14) +
;;;;   each of 91Ch, FB6h, 16AAh, 2081h, 3651h, A2F9h; R0 the angle t * b >> 16
;;;;   as a signed halfword, R1 a, R3 b (32-bit products, arithmetic shifts).
;;;; - ArcTan2 (0Ah): the angle of (R0, R1) as a 16-bit turn: on an axis 0,
;;;;   4000h, 8000h or C000h; else ArcTan of the smaller over the larger, moved
;;;;   to its octant; R1 that ArcTan's a, R3 170h.
;;;; - GetBiosChecksum (0Dh): BAAE187Fh, the GBA's BIOS's.
;;;; - BgAffineSet (0Eh), ObjAffineSet (0Fh): the angle's high byte one of 256
;;;;   steps, its sine and cosine in 1.14 cut toward zero; pa = sx cos >> 14,
;;;;   pb = -(sx sin >> 14), pc = sy sin >> 14, pd = sy cos >> 14; BgAffineSet's
;;;;   start the origin less the matrix times the screen point.
;;;; - RegisterRamReset (01h), SoftReset (00h), MidiKey2Freq (1Fh), MultiBoot
;;;;   (25h: no cable, R0 1), SoundBias (19h: the level at once, 0 or 200h),
;;;;   SoundDriverGetJumpList (2Ah: 36 pointers to a call that returns).
;;;; - The BIOS's sound driver (1Ah-1Eh, 20h-24h, 28h, 29h, 2Fh) is not
;;;;   described: each returns at once, said once (the games' own players run
;;;;   without it).

(in-package :sys.gba)

(defmacro mul32 (a b) "the signed 32-bit product of A and B, as the ARM7TDMI's MUL gives it" `(s32 (* ,a ,b)))

(defconstant +bios-nop+ #x3FF0)          ; a call in the BIOS that returns at once (SoundDriverGetJumpList's)

;;; ---- arithmetic ------------------------------------------------------------------------------------------

(declaim (type s64 *atan-a* *atan-b*))
(defparameter *atan-a* 0)
(defparameter *atan-b* 0)

(defun bios-arctan (tangent)
  "the angle of TANGENT (1.14) as a signed halfword; its a and b in *ATAN-A*, *ATAN-B*"
  (declare (type s64 tangent))
  (let* ((a (s32 (- 0 (ash (mul32 tangent tangent) -14)))) (b (+ (ash (mul32 #xA9 a) -14) #x390)))
    (declare (type s64 a b))
    (setq b (+ (ash (mul32 b a) -14) #x91C))
    (setq b (+ (ash (mul32 b a) -14) #xFB6))
    (setq b (+ (ash (mul32 b a) -14) #x16AA))
    (setq b (+ (ash (mul32 b a) -14) #x2081))
    (setq b (+ (ash (mul32 b a) -14) #x3651))
    (setq b (+ (ash (mul32 b a) -14) #xA2F9))
    (setq *atan-a* a *atan-b* b)
    (sext 16 (wrap 16 (ash (mul32 tangent b) -16)))))

(defun bios-arctan2 (x y)
  "the angle of (X, Y) as a 16-bit turn; *ATAN-A* the ArcTan's a where one ran"
  (declare (type s64 x y))
  (cond ((= y 0) (if (>= x 0) 0 #x8000))
        ((= x 0) (if (>= y 0) #x4000 #xC000))
        (t (let ((over-x (if (= x -1) (s32 (- 0 (ash y 14))) (truncate (s32 (ash y 14)) x)))
                 (over-y (if (= y -1) (s32 (- 0 (ash x 14))) (truncate (s32 (ash x 14)) y))))
             (declare (type s64 over-x over-y))
             (wrap 16 (if (>= y 0)
                          (cond ((and (>= x 0) (>= x y)) (bios-arctan over-x))
                                ((and (< x 0) (>= (- 0 x) y)) (+ (bios-arctan over-x) #x8000))
                                (t (- #x4000 (bios-arctan over-y))))
                          (cond ((and (<= x 0) (> (- 0 x) (- 0 y))) (+ (bios-arctan over-x) #x8000))
                                ((and (> x 0) (>= x (- 0 y))) (bios-arctan over-x))
                                (t (- #xC000 (bios-arctan over-y))))))))))

;;; ---- the affine sets -------------------------------------------------------------------------------------

;; the sine of each of 256 steps around the circle in 1.14, cut toward zero (made when the table expands)
(defmacro define-sine-table ()
  `(progn
     (declaim (type (simple-array (signed-byte 32) (256)) *bios-sine*))
     (defparameter *bios-sine*
       (make-array 256 :element-type '(signed-byte 32)
                       :initial-contents ',(loop for i below 256
                                                 collect (truncate (* (sin (* i (/ (* 2 (acos -1d0)) 256))) 16384)))))))
(define-sine-table)

(defun bios-sin (angle) (declare (type u32 angle)) (aref *bios-sine* (logand (ash angle -8) #xFF)))
(defun bios-cos (angle) (declare (type u32 angle)) (aref *bios-sine* (logand (+ (ash angle -8) 64) #xFF)))

(defun bios-bg-affine-set (src dst count)
  (declare (type u32 src dst count))
  (let ((s src) (d dst))
    (declare (type u32 s d))
    (dotimes (i count)
      (let* ((ox (s32 (cr32 s))) (oy (s32 (cr32 (+ s 4)))) (cx (sext 16 (cr16 (+ s 8)))) (cy (sext 16 (cr16 (+ s 10))))
             (sx (sext 16 (cr16 (+ s 12)))) (sy (sext 16 (cr16 (+ s 14)))) (angle (cr16 (+ s 16)))
             (pa (ash (* sx (bios-cos angle)) -14)) (pb (- 0 (ash (* sx (bios-sin angle)) -14)))
             (pc (ash (* sy (bios-sin angle)) -14)) (pd (ash (* sy (bios-cos angle)) -14)))
        (declare (type s64 ox oy cx cy sx sy pa pb pc pd) (type u32 angle))
        (cw16 d (wrap 16 pa)) (cw16 (+ d 2) (wrap 16 pb)) (cw16 (+ d 4) (wrap 16 pc)) (cw16 (+ d 6) (wrap 16 pd))
        (cw32 (+ d 8) (wrap 32 (- ox (+ (* pa cx) (* pb cy)))))
        (cw32 (+ d 12) (wrap 32 (- oy (+ (* pc cx) (* pd cy))))))
      (setq s (wrap 32 (+ s 20)) d (wrap 32 (+ d 16)))))
  nil)

(defun bios-obj-affine-set (src dst count stride)
  (declare (type u32 src dst count stride))
  (let ((s src) (d dst))
    (declare (type u32 s d))
    (dotimes (i count)
      (let* ((sx (sext 16 (cr16 s))) (sy (sext 16 (cr16 (+ s 2)))) (angle (cr16 (+ s 4))))
        (declare (type s64 sx sy) (type u32 angle))
        (cw16 d (wrap 16 (ash (* sx (bios-cos angle)) -14)))
        (cw16 (wrap 32 (+ d stride)) (wrap 16 (- 0 (ash (* sx (bios-sin angle)) -14))))
        (cw16 (wrap 32 (+ d (* 2 stride))) (wrap 16 (ash (* sy (bios-sin angle)) -14)))
        (cw16 (wrap 32 (+ d (* 3 stride))) (wrap 16 (ash (* sy (bios-cos angle)) -14))))
      (setq s (wrap 32 (+ s 8)) d (wrap 32 (+ d (* 4 stride))))))
  nil)

;;; ---- resets ----------------------------------------------------------------------------------------------

(defun bios-register-ram-reset (flags)
  "the memories and registers FLAGS names put back as the BIOS leaves them; DISPCNT 80h whatever FLAGS says"
  (declare (type u32 flags))
  (cw16 #x04000000 #x0080)
  (when (logbitp 0 flags) (guest-zero +ewram-base+ +ewram-size+))
  (when (logbitp 1 flags) (guest-zero +iwram-base+ (- +iwram-size+ #x200)))
  (when (logbitp 2 flags) (guest-zero +pal-base+ +pal-size+) (mark-palette))
  (when (logbitp 3 flags)
    (guest-zero +vram-base+ +vram-size+)
    (dotimes (u (ash +vram-size+ -12)) (mark-vram (ash u 12))))
  (when (logbitp 4 flags) (guest-zero +oam-base+ +oam-size+))
  (when (logbitp 5 flags)
    (cw16 #x04000128 0) (cw16 #x04000134 #x8000) (cw16 #x0400012A 0) (cw16 #x04000140 0)
    (cw32 #x04000150 0) (cw32 #x04000154 0))
  (when (logbitp 6 flags)
    (cw16 #x04000060 0) (cw16 #x04000062 0) (cw16 #x04000064 0) (cw16 #x04000068 0) (cw16 #x0400006C 0)
    (cw16 #x04000070 0) (cw16 #x04000072 0) (cw16 #x04000074 0) (cw16 #x04000078 0) (cw16 #x0400007C 0)
    (cw16 #x04000080 0) (cw16 #x04000082 0) (cw16 #x04000084 0)
    (cw16 #x04000088 #x0200)
    (let ((at #x90)) (declare (type u32 at)) (loop while (< at #xA0) do (cw32 (+ #x04000000 at) 0) (setq at (+ at 4)))))
  (when (logbitp 7 flags)
    (let ((at 4)) (declare (type u32 at))
      (loop while (< at #x56) do (unless (= at 6) (cw16 (+ #x04000000 at) 0)) (setq at (+ at 2))))
    (cw16 #x04000020 #x100) (cw16 #x04000026 #x100) (cw16 #x04000030 #x100) (cw16 #x04000036 #x100)
    (let ((at #xB0)) (declare (type u32 at)) (loop while (< at #xE0) do (cw16 (+ #x04000000 at) 0) (setq at (+ at 2))))
    (let ((at #x100)) (declare (type u32 at)) (loop while (< at #x110) do (cw16 (+ #x04000000 at) 0) (setq at (+ at 2))))
    (cw16 #x04000200 0) (cw16 #x04000202 #xFFFF) (cw16 #x04000204 0) (cw16 #x04000208 0))
  nil)

(defun bios-soft-reset ()
  "SoftReset: IWRAM's top 200h bytes (the stacks, the BIOS's flags, the handler) cleared, R0-R12 0, the IRQ and
   supervisor stacks set with their LR and SPSR 0, system mode in ARM state, from EWRAM's start when the byte at
   03007FFAh asks for it, else from the cartridge's"
  (let ((entry (if (= (cr8 #x03007FFA) 0) +rom-base+ +ewram-base+)) (c *cpu*))
    (declare (type u32 entry))
    (guest-zero (+ +iwram-base+ (- +iwram-size+ #x200)) #x200)
    (cpu-mode-set +mode-irq+)
    (setf (gr 13) #x03007FA0 (gr 14) 0)
    (arm-set-spsr-of c 0)
    (cpu-mode-set +mode-svc+)
    (setf (gr 13) #x03007FE0 (gr 14) 0)
    (arm-set-spsr-of c 0)
    (cpu-mode-set #x1F)
    (arm-write-cpsr c #x1F)
    (dotimes (i 13) (setf (gr i) 0))
    (setf (gr 13) #x03007F00)
    (cpu-jump entry))
  nil)

;;; ---- MidiKey2Freq ------------------------------------------------------------------------------------------

;; 2^(i / 12) times 2^31, for i a semitone of the octave: made when the table expands
(defmacro define-pitch-table ()
  `(progn
     (declaim (type (simple-array u32 (12)) *bios-pitch*))
     (defparameter *bios-pitch*
       (make-array 12 :element-type 'u32
                      :initial-contents ',(loop for i below 12
                                                collect (round (* (expt 2d0 (/ i 12d0)) 2147483648d0)))))))
(define-pitch-table)

(defun bios-pitch (key)
  "2^((KEY - 180) / 12) times 2^32, KEY 0 to 179"
  (declare (type u32 key))
  (ash (aref *bios-pitch* (mod key 12)) (- (floor key 12) 14)))

(defun bios-midi-key-2-freq (wave key fine)
  "the wave's sample rate (its word at WAVE + 4) at the MIDI key KEY and the fraction FINE / 256 of a semitone:
   rate / 2^((180 - key) / 12), on a straight line from the key to the next one; a key past 178 is 178 and 255 / 256"
  (declare (type u32 wave key fine))
  (let* ((rate (cr32 (+ wave 4))) (k (min key 178)) (f (if (> key 178) 255 (logand fine #xFF)))
         (at (bios-pitch k)) (step (- (bios-pitch (+ k 1)) at)))
    (declare (type u32 rate k f at step))
    (wrap 32 (ash (* rate (+ at (ash (* step (ash f 24)) -32))) -32))))
