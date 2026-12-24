;;;; tia.lisp - the TIA: the line, its objects, the picture, the collisions, HMOVE and the input ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An MOS custom chip that makes the picture and the sound from what the
;;;; program writes to it. This file holds the line's clock, WSYNC (the CPU's
;;;; halt), RSYNC, VSYNC and VBLANK (the frame's edges), the playfield, the
;;;; five movable objects, the collision latches, HMOVE and the six input ports;
;;;; the palette is in pal.lisp, the sound is not described yet (README.md).
;;;;
;;;; The line: 228 colour clocks, one CPU cycle three of them [SPG 3.1, 3.2;
;;;; SPG TIA 1A 2.D], the pixel x at colour clock 68 + x [TIAHWNOTES]. The
;;;; counter runs 0 to 227 and restarts the line at its wrap. [TIAHWNOTES]
;;;; describes the counter as a polynomial counter that steps once every four
;;;; colour clocks; the model counts colour clocks, which gives the same counts
;;;; (the plan's way, [VCSFACTS tia.md]).
;;;;
;;;; The order in a cycle: a write is taken "when the 02 clock goes from high to
;;;; low", the end of the CPU cycle, so all three of the cycle's colour clocks
;;;; run before the access [SPG TIA 1A 1; VCSFACTS tia.md]. A write on cycle k
;;;; lands at colour clock 3k. What the write then reaches is on a grid fixed to
;;;; the register: a colour register's latch is transparent to the output mux, so
;;;; the pixel the write lands on already shows it, and a strobe's plant is one
;;;; clock after its level rises; the rest commit one clock later than that and
;;;; the playfield's two [VCSFACTS tia.md, sections 4, 8 and 9; MISSINGNO].
;;;;
;;;; The movable objects are not placed at a pixel; each has a position
;;;; counter of 40 counts clocked by MOTCK, a two-phase clock that runs only
;;;; while horizontal blank is off, and a serialiser that draws when the
;;;; counter decodes a copy [TIAHWNOTES; VCSFACTS tia.md, sections 9 to 17].
;;;; A strobe grounds the counter's divider to its pinned phase, and the next
;;;; wraps give the landing: a missile or the ball at four clocks, a player at
;;;; five, or at two and three clocks after a blank's end. The copies of NUSIZ
;;;; are extra decodes of the same counter. HMOVE feeds each object extra
;;;; clocks on a line-fixed grid, and its latch stretches the blank by eight
;;;; clocks. The behaviour of the model is the one the MIT missingno emulator
;;;; (commit 1c54ae9) fits to the suite [MISSINGNO], written here in the
;;;; normalized vocabulary; the sources of each rule are [VCSFACTS tia.md].
;;;;
;;;; WSYNC drives the CPU's RDY low until the line's next colour clock 0 [SPG
;;;; TIA 1A 2.D, SPG WSYNC]; the 6502's RDY holds only a read, never a write, so
;;;; a write cycle always completes and the CPU holds at its next read
;;;; [MCS6500 "Ready"; VCSFACTS bus.md]. The CPU's RDY is the 6502's own line
;;;; (src/isa/m6502), which mem.lisp releases; the RIOT counts through the
;;;; hold (riot.lisp).

(in-package :sys.a2600)

;;; ---- the line and the frame ----------------------------------------------------------------------

(defconstant +line-clocks+ 228)   ; a line, and the 68 clocks of blank before its first
                                  ; pixel: one CPU cycle is three of them (SPG 3.1, 3.2)
(defconstant +blank-end+ 68)      ; the line's horizontal blank [TIAHWNOTES]
(defconstant +blank-late+ 76)     ; and with the HMOVE comb: eight clocks more [VCSFACTS tia.md]

;; the picture: 160 dots across, the region's window's rows (README.md, a choice)
(defconstant +win-w+ 160)
(defconstant +win-h+ 264)

(defun win-first ()
  "the window's first row, counted from a frame's first line (its VSYNC's end)"
  (if (/= *region* +ntsc+) 27 19))

(defun win-height ()
  "the window's rows: 228 on NTSC, 264 on PAL/SECAM (README.md, a choice)"
  (if (/= *region* +ntsc+) +win-h+ 228))

;; the collision latches, one byte each as the read registers $00 to $07 put them: D7 and D6 are a pair each
;; (src/isa/tia/pixel.lisp has them), but CXBLPF's D6 is unused [SPG read summary; 2K6SPECS "Video Collision"]
(declaim (type u16 *hclk* *hbrelease*) (type u64 *cclk*) (type u8 *vsync* *wsync*)
         (type (simple-array (unsigned-byte 8) (45)) *tia-r*)
         (type (simple-array (unsigned-byte 8) (8)) *cx*)
         (type (simple-array (unsigned-byte 64) (4)) *inpt-charge*) (type u8 *latch0* *latch1*)
         (type u8 *wreg* *wval* *wdelay* *rsync-in*))
(defparameter *hclk* 0)               ; the line's colour clock, 0 to 227
(defparameter *hbrelease* 68)         ; where this line's blank ends: 68, or 76 with the comb
(defparameter *cclk* 0)               ; the colour clocks since power on
(defparameter *vsync* 0)              ; VSYNC D1
(defparameter *wsync* 0)              ; the WSYNC latch: the CPU's RDY is low while it is set
(defparameter *tia-r* (make-array 45 :element-type '(unsigned-byte 8) :initial-element 0)
  "the write registers $00 to $2C, latched as the hardware latches them")
(defparameter *cx* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
  "the eight collision read registers' latches")
(defparameter *inpt-charge* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0)
  "per dumped port: the colour clock its dump last ended at")
(defparameter *latch0* 1)             ; INPT4's latch
(defparameter *latch1* 1)             ; INPT5's latch
(defparameter *rsync-in* 0)           ; colour clocks until RSYNC restarts the line
(defparameter *grp0o* 0)              ; player 0's old GRP, for VDELP0
(defparameter *grp1o* 0)              ; player 1's old GRP, for VDELP1
(defparameter *enablo* 0)             ; the ball's old enable bit, for VDELBL

;;; ---- VBLANK's three bits ------------------------------------------------------------------------

(defun vblank-bit (n)
  "bit N of the VBLANK register"
  (declare (type u8 n))
  (if (logtest (aref *tia-r* 1) (ash 1 n)) 1 0))

(defun tia-pins-update ()
  "the fire latches follow the pins while the latches are enabled: a pin low clears its latch
   [SPG TIA 1A 8.C]: the program sees a press it held while it enabled the latch"
  (when (= (vblank-bit 6) 1)
    (when (= (aref *fire-pin* 0) 0) (setq *latch0* 0))
    (when (= (aref *fire-pin* 1) 0) (setq *latch1* 0)))
  nil)

;;; ---- the registers the picture reads --------------------------------------------------------------

(defun tia-ctrlpf () (aref *tia-r* #x0A))

(defun tia-nusiz (i)
  "object I's NUSIZ: a missile shares its player's register"
  (declare (type u8 i))
  (if (< i 2) (aref *tia-r* (+ #x04 i)) (aref *tia-r* (+ #x04 (- i 2)))))

(defun tia-grp (p)
  "player P's graphics register as it is drawn: its own with VDEL off, its old one with it on"
  (declare (type u8 p))
  (let ((old (if (= p 0) *grp0o* *grp1o*))
        (vdel (logand (aref *tia-r* (+ #x25 p)) 1)))
    (declare (type u8 old vdel))
    (if (= vdel 0) (aref *tia-r* (+ #x1B p)) old)))

(defun tia-reflect (p)
  "player P's REFP D3"
  (declare (type u8 p))
  (logand (ash (aref *tia-r* (+ #x0B p)) -3) 1))

(defun tia-ball-enabled ()
  "the ball's ENABL bit as the beam draws it, VDELBL-selected"
  (if (= (logand (aref *tia-r* #x27) 1) 0)
      (logand (ash (aref *tia-r* #x1F) -1) 1)
      *enablo*))

(defun tia-player-mode (i)
  "the low three bits of object I's NUSIZ, the copy and width mode"
  (declare (type u8 i))
  (logand (tia-nusiz i) 7))

(defun tia-player-pixel-clocks (mode)
  "clocks one bit of a player lasts: 2 at double width, 4 at quad, else 1"
  (declare (type u8 mode))
  (let ((m (logand mode 7)))
    (declare (type u8 m))
    (cond ((= m 5) 2) ((= m 7) 4) (t 1))))

(defun tia-copy-decode-p (mode count)
  "T when a counter's COUNT decodes a copy under MODE: the wrap (39), and the close
   (3), medium (7) and wide (15) counts the low three bits enable [TIAHWNOTES]"
  (declare (type u8 mode count))
  (let ((m (logand mode 7)))
    (declare (type u8 m))
    (cond ((= count 39) 1)
          ((= count 3) (if (or (= m 1) (= m 3)) 1 0))
          ((= count 7) (if (or (= m 2) (= m 3) (= m 6)) 1 0))
          ((= count 15) (if (or (= m 4) (= m 6)) 1 0))
          (t 0))))

;;; ---- the position counters -----------------------------------------------------------------------
;;; Each object (0 and 1 the players, 2 and 3 the missiles, 4 the ball) has a
;;; 40-count position and a two-phase clock's quarter. One MOTCK edge steps the
;;; quarter; the quarter's wrap steps the count. A decode caught at one wrap is
;;; delivered at the next, the silicon's "full cycle of the two-phase clock".
;;; RESxx grounds the quarter to 2, two MOTCK edges short of a wrap, and the
;;; landing follows from where MOTCK is gated.

(defconstant +counts+ 40)
(defconstant +main-decode+ 39)

(declaim (type (simple-array (unsigned-byte 8) (5)) *pcnt* *cph* *cpending* *chold* *rpend* *cdeliv* *cpre* *cscan* *cslead* *csbit* *csleft* *cslag*))
(declaim (type (simple-array (unsigned-byte 64) (5)) *cwrap-clk*))
(defparameter *pcnt* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cph* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the two-phase clock's quarter, 0 to 3")
(defparameter *cpending* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: a START caught at a wrap, waiting for the next")
(defparameter *chold* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: a reset strobe's level holds the decode at the wrap it spans")
(defparameter *rpend* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: a reset strobe written on this clock, its plant on the next")
(defparameter *cdeliv* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the last wrap delivered a START")
(defparameter *cpre* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the START-pending value that wrap caught, before its retime")
(defparameter *cwrap-clk* (make-array 5 :element-type '(unsigned-byte 64) :initial-element 0)
  "per object: the colour clock its last wrap ran on")
(defparameter *cscan* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per player: its scan as it stood before its last wrap")
(defparameter *cslead* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *csbit* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *csleft* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cslag* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tia-pc-advance (i)
  "one MOTCK edge for object I: T when the one-wrap START-pending latch delivers. A reset
   strobe's level holds the wrap's whole body: the ring still steps, but a held wrap
   neither retimes the latch nor counts [MISSINGNO counter.rs]"
  (declare (type u8 i))
  (setf (aref *cph* i) (logand (+ (aref *cph* i) 1) 3))
  (if (/= (aref *chold* i) 0)
      0
      (if (/= (aref *cph* i) 0)
          0
          (let ((deliver (aref *cpending* i)))
            (declare (type u8 deliver))
            (setf (aref *cdeliv* i) (if (= deliver 1) 1 0)
                  (aref *cpre* i) deliver
                  (aref *cwrap-clk* i) *cclk*)
            (setf (aref *cpending* i)
                  (if (= i 4) (if (= (aref *pcnt* i) +main-decode+) 1 0)
                      (tia-copy-decode-p (tia-player-mode i) (aref *pcnt* i))))
            (setf (aref *pcnt* i) (mod (+ (aref *pcnt* i) 1) +counts+))
            deliver))))

(defun tia-pc-plant (i)
  "RESxx: the count at zero, and the two-phase clock grounded two edges short of a wrap"
  (declare (type u8 i))
  (setf (aref *pcnt* i) 0 (aref *cph* i) 2)
  nil)

(defun tia-pc-inject (i)
  "a START put straight into the pending latch (RESBL, or a re-homed missile tail)"
  (declare (type u8 i))
  (setf (aref *cpending* i) 1)
  nil)

(defun tia-pc-clk (i)
  "object I's colour-clock position in the line, 0 to 159"
  (declare (type u8 i))
  (mod (+ (* 4 (aref *pcnt* i)) (aref *cph* i)) 160))

;;; ---- the players ---------------------------------------------------------------------------------

(defconstant +player-start-latch+ 1)
(defconstant +serial-tail+ 1)

(declaim (type (simple-array (unsigned-byte 8) (2)) *pscn* *plead* *pbit* *pleft* *plag*))
(defparameter *pscn* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)
  "per player: T while its serialiser walks the eight bits")
(defparameter *plead* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pbit* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *pleft* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *plag* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tia-scan-advance (p)
  "one MOTCK edge of player P's serialiser: its lead, its stretched lag, then its bits"
  (declare (type u8 p))
  (when (= (aref *pscn* p) 1)
    (if (> (aref *plead* p) 0)
        (setf (aref *plead* p) (- (aref *plead* p) 1))
        (if (> (aref *plag* p) 0)
            (setf (aref *plag* p) (- (aref *plag* p) 1))
            (progn
              (setf (aref *pleft* p) (- (aref *pleft* p) 1))
              (when (= (aref *pleft* p) 0)
                (let ((bit (+ (aref *pbit* p) 1)))
                  (declare (type u8 bit))
                  (if (= bit 8)
                      (setf (aref *pscn* p) 0)
                      (progn
                        (setf (aref *pbit* p) bit)
                        (setf (aref *pleft* p)
                              (tia-player-pixel-clocks (tia-nusiz p)))))))))))
  nil)

(defun tia-player-tick (p)
  "one MOTCK edge of player P, and a copy's START when the counter delivers one"
  (declare (type u8 p))
  (tia-scan-advance p)
  (when (= (tia-pc-advance p) 1)
    (setf (aref *cscan* p) (aref *pscn* p) (aref *cslead* p) (aref *plead* p)
          (aref *csbit* p) (aref *pbit* p) (aref *csleft* p) (aref *pleft* p)
          (aref *cslag* p) (aref *plag* p))
    (let ((clocks (tia-player-pixel-clocks (tia-nusiz p))))
      (declare (type u8 clocks))
      (setf (aref *pscn* p) 1
            (aref *plead* p) (+ +player-start-latch+ +serial-tail+)
            (aref *pbit* p) 0
            (aref *pleft* p) clocks
            (aref *plag* p) (if (> clocks 1) 1 0))))
  nil)

(defun tia-player-output (p)
  "T when player P's serialiser puts out a lit pixel on this colour clock"
  (declare (type u8 p))
  (if (and (= (aref *pscn* p) 1) (= (aref *plead* p) 0) (= (aref *plag* p) 0))
      (let ((grp (tia-grp p))
            (bit (if (= (tia-reflect p) 1) (aref *pbit* p) (- 7 (aref *pbit* p)))))
        (declare (type u8 grp bit))
        (ldb (byte 1 bit) grp))
      0))

;;; ---- the missiles and the ball -------------------------------------------------------------------
;;; Both draw through a width gate: a delivered START burns one select-network
;;; clock and then lights the object for its width in counts. A reset strobe
;;; kills a gate that has not shown a pixel yet, including the one landing on
;;; the kill clock (the ball's and the missile's erasure) [VCSFACTS tia.md,
;;; section 12; the suite's collision/resbl-kill.asm].

(declaim (type (simple-array (unsigned-byte 8) (5)) *glead* *gleft* *guns*))
(defparameter *glead* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *gleft* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *guns* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: a START delivered, its first pixel not yet sampled")

(defun tia-gate-advance (i)
  "one MOTCK edge of object I's width gate"
  (declare (type u8 i))
  (if (> (aref *glead* i) 0)
      (setf (aref *glead* i) (- (aref *glead* i) 1))
      (progn
        (setf (aref *guns* i) 0)
        (when (> (aref *gleft* i) 0)
          (setf (aref *gleft* i) (- (aref *gleft* i) 1)))))
  nil)

(defun tia-gate-start (i width)
  "a delivered START opens object I's gate WIDTH counts later"
  (declare (type u8 i width))
  (setf (aref *glead* i) +serial-tail+
        (aref *gleft* i) width
        (aref *guns* i) 1)
  nil)

(defun tia-gate-kill (i)
  "a reset strobe clears a scan that has not shown a pixel yet"
  (declare (type u8 i))
  (when (or (> (aref *glead* i) 0) (= (aref *guns* i) 1))
    (setf (aref *glead* i) 0 (aref *gleft* i) 0 (aref *guns* i) 0))
  nil)

(defun tia-missile-width (m)
  "missile M's width from NUSIZ D5 and D4: 1, 2, 4 or 8 pixels"
  (declare (type u8 m))
  (ash 1 (logand (ash (tia-nusiz (+ 2 m)) -4) 3)))

(defun tia-ball-width ()
  "the ball's width from CTRLPF D5 and D4: 1, 2, 4 or 8 pixels"
  (ash 1 (logand (ash (tia-ctrlpf) -4) 3)))

(defun tia-missile-tick (m)
  "one MOTCK edge of missile M, and a copy's START when the counter delivers one"
  (declare (type u8 m))
  (let ((i (+ 2 m)))
    (tia-gate-advance i)
    (when (= (tia-pc-advance i) 1)
      (tia-gate-start i (tia-missile-width m))))
  nil)

(defun tia-ball-tick ()
  "one MOTCK edge of the ball, and its START when the counter delivers one"
  (tia-gate-advance 4)
  (when (= (tia-pc-advance 4) 1)
    (tia-gate-start 4 (tia-ball-width)))
  nil)

(defun tia-missile-output (m)
  "T when missile M lights this clock: enabled, not held by RESMP, and its gate lit"
  (declare (type u8 m))
  (let ((i (+ 2 m)))
    (if (and (= (logand (aref *tia-r* (+ #x1D m)) 2) 2)
             (= (logand (aref *tia-r* (+ #x28 m)) 2) 0)
             (= (aref *glead* i) 0)
             (> (aref *gleft* i) 0))
        1 0)))

(defun tia-ball-output ()
  "T when the ball lights this clock"
  (if (and (= (tia-ball-enabled) 1)
           (= (aref *glead* 4) 0)
           (> (aref *gleft* 4) 0))
      1 0))

(defun tia-resmp-release (m)
  "RESMP M cleared: the missile's counter re-homes five, eight or twelve counts before its
   player's, which is six, nine or thirteen colour clocks, by the player's width
   [VCSFACTS tia.md, section 11]"
  (declare (type u8 m))
  (let* ((mode (tia-player-mode m))
         (centre (cond ((= mode 5) 8) ((= mode 7) 12) (t 5)))
         (clk (mod (+ (tia-pc-clk m) 160 (- centre)) 160)))
    (declare (type u8 mode centre) (type u16 clk))
    (setf (aref *pcnt* (+ 2 m)) (floor clk 4)
          (aref *cph* (+ 2 m)) (logand clk 3)))
  nil)

(defun tia-obj-tick (i)
  "one MOTCK edge of object I"
  (declare (type u8 i))
  (cond ((< i 2) (tia-player-tick i))
        ((< i 4) (tia-missile-tick (- i 2)))
        (t (tia-ball-tick)))
  nil)

(defun tia-obj-output (i)
  "T when object I puts out a pixel this clock"
  (declare (type u8 i))
  (cond ((< i 2) (tia-player-output i))
        ((< i 4) (tia-missile-output (- i 2)))
        (t (tia-ball-output))))

;;; ---- the playfield -------------------------------------------------------------------------------
;;; The playfield is beam-derived: its serialiser reads the registers once per
;;; four-clock cell, so a write in the middle of a cell shows from the next.

(declaim (type (simple-array (unsigned-byte 8) (3)) *pf-lat*))
(defparameter *pf-lat* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tia-pf-latch ()
  "latch the playfield's three registers for the cell that starts now"
  (dotimes (i 3)
    (declare (type u8 i))
    (unless (= (aref *pf-lat* i) (aref *tia-r* (+ #x0D i)))
      (setf (aref *pf-lat* i) (aref *tia-r* (+ #x0D i)))
      (tia-picture-changed)))
  nil)

;;; ---- the pixel and the collisions -----------------------------------------------------------------
;;; What a dot shows, and which things are at one dot, is src/isa/tia/pixel.lisp. A pair is latched each clock from
;;; the serial outputs, gated only by VBLANK D1, not by horizontal blank or the comb [SPG 10.0; VCSFACTS tia.md,
;;; section 14]: pair N is D7 (N even) or D6 of the collision register N / 2.

(define-layer-rows tia-picture isa.tia:picture
  (:now +win-w+ (win-height))
  (r i (aref *tia-r* i))
  (latch i (aref *pf-lat* i))
  (colours i (ash (pal-byte (* i 2)) -8))
  (collision n (setf (aref *cx* (ash n -1)) (logior (aref *cx* (ash n -1)) (if (logtest n 1) #x40 #x80)))))

(defun tia-row ()
  "the window's row that the beam is on; past the last one outside the window"
  (wrap 32 (- *frame-lines* (win-first))))

(defun tia-row-over (row x)
  "ROW ends at dot X: it is dark from there on"
  (declare (type u32 row x))
  (when (< row (win-height))
    (loop while (< x +win-w+) do
      (tia-picture-dot x row 0 0 0 0 0 1)
      (setq x (+ x 1)))
    (tia-picture-line row))
  nil)

(defun tia-line-over (x)
  "the beam's row ends at dot X"
  (declare (type u32 x))
  (tia-row-over (tia-row) x)
  nil)

(defun tia-line-stop ()
  "the row ends where the beam stands"
  (tia-line-over (if (>= *hclk* +blank-end+) (- *hclk* +blank-end+) 0)))

(defun tia-frame-stop ()
  "the frame ends where the beam stands: the row that it has begun, if any, ends there, and the rows that it never came to are
   dark. A frame that had no row at all leaves the picture as it is"
  (when (>= *frame-lines* (win-first))
    (let ((row (tia-row)))
      (declare (type u32 row))
      (when (> *hclk* +blank-end+)
        (tia-line-stop)
        (setq row (+ row 1)))
      (loop while (< row (win-height)) do
        (tia-row-over row 0)
        (setq row (+ row 1)))))
  nil)

;;; ---- the motion clocks ---------------------------------------------------------------------------
;;; HMOVE latches SEC, which arms the five more-motion latches and loads a 4-bit
;;; ripple counter with 15. On each H@1 grid clock every latched object gets an
;;; extra clock, and its latch clears where the ripple equals its value's high
;;; nibble with D7 inverted. On H@2 the ripple steps down. A latch that dodges
;;; its match never clears and stuffs a clock every line (Cosmic Ark). A value
;;; read at H@2 is compared, so a rewrite mid-count acts a clock later.
;;; [TIAHWNOTES; VCSFACTS tia.md, sections 15 to 17; MISSINGNO]

(declaim (type u8 *marm* *mjust* *mrip* *mextp* *mexta*)
         (type (simple-array (unsigned-byte 8) (5)) *mmore* *mhm* *mhcap* *subsume* *merge*
               *mergef* *mergeb*))
(defparameter *marm* 0)               ; SEC: 0 idle, 1 set, 2 sampled, 3 clocked
(defparameter *mjust* 0)              ; T on the strobe's own clock
(defparameter *mrip* #xFF)            ; the ripple counter, 0 to 15; 255 at rest
(defparameter *mextp* #xFF)           ; the comb's SEC countdown; 255 none
(defparameter *mexta* 0)              ; T once the comb is armed for this line
(defparameter *mmore* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *mhm* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: HMP0, HMP1, HMM0, HMM1 or HMBL")
(defparameter *mhcap* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the motion value captured at the last H@2")
(defparameter *subsume* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: a merged pulse's stretched high covers the next MOTCK edge")
(defparameter *merge* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: this grid clock's stuffed pulse rides a firing MOTCK")
(defparameter *mergef* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the merge delivers its second advance before the next sample")
(defparameter *mergeb* (make-array 5 :element-type '(unsigned-byte 8) :initial-element 0)
  "per object: the player's bit-0 guard consumes the merge's second transfer")

(defun tia-move-step (motck)
  "one colour clock of the motion engine: SEC, the ripple, the stuffed clocks"
  (declare (type u8 motck))
  ;; every H@2 captures the motion registers: the comparator reads this, never the file
  (when (= (mod *hclk* 4) 3)
    (dotimes (i 5)
      (declare (type u8 i))
      (setf (aref *mhcap* i) (aref *mhm* i))))
  (let ((strobed *mjust*) (skip 0))
    (declare (type u8 strobed skip))
    (setq *mjust* 0)
    (cond ((and (= *marm* 1) (= (mod *hclk* 4) 3) (= strobed 0))
           (setq *marm* 2 skip 1))
          ((and (= *marm* 2) (= (mod *hclk* 4) 1))
           (setq *marm* 3 skip 1))
          ((and (= *marm* 3) (= (mod *hclk* 4) 3))
           (setq *marm* 0 skip 1)
           (dotimes (i 5)
             (declare (type u8 i))
             (setf (aref *mmore* i) 1))
           (setq *mrip* 15))
          (t nil))
    (when (= skip 0)
      (cond
        ((= (mod *hclk* 4) 3)
         (if (or (= *mrip* #xFF) (= *mrip* 0))
             (setq *mrip* #xFF)
             (setq *mrip* (- *mrip* 1))))
        ((and (= (mod *hclk* 4) 1) (= (tia-any-move) 1))
         (let ((rip (if (= *mrip* #xFF) 15 *mrip*)))
           (declare (type u8 rip))
           (dotimes (i 5)
             (declare (type u8 i))
             (when (and (= (aref *mmore* i) 1)
                        (= rip (logxor (ash (aref *mhcap* i) -4) 7)))
               (setf (aref *mmore* i) 0))
             (setf (aref *merge* i) (aref *mmore* i))
             (when (= (aref *merge* i) 1)
               (setf (aref *mergef* i) (tia-merge-fires i)
                     (aref *mergeb* i) (tia-merge-blocked i))
               (when (= motck 0)
                 (tia-obj-tick i)
                 (setf (aref *merge* i) 0))))))
        (t nil)))
    nil))

(defun tia-any-move ()
  "T when any object's more-motion latch is still set"
  (let ((any 0))
    (declare (type u8 any))
    (dotimes (i 5)
      (declare (type u8 i))
      (when (= (aref *mmore* i) 1) (setq any 1)))
    any))

(defun tia-ext-decode ()
  "the comb's SEC countdown, one colour clock"
  (when (/= *mextp* #xFF)
    (if (= *mextp* 0)
        (setq *mextp* #xFF *mexta* 1)
        (setq *mextp* (- *mextp* 1))))
  nil)

(defun tia-hmove-strobe ()
  "HMOVE: start SEC and the comb's decode"
  (setq *marm* 1 *mjust* 1 *mextp* 3)
  nil)

(defun tia-merge-fires (i)
  "T when a stuffed clock merging into object I's MOTCK delivers its second advance
   before the next sample: the player's scan state, the missile's inert phase, the
   ball always [MISSINGNO]"
  (declare (type u8 i))
  (cond ((< i 2)
         (let ((clocks (tia-player-pixel-clocks (tia-nusiz i)))
               (class (if (= (tia-player-pixel-clocks (tia-nusiz i)) 1) 1 3)))
           (declare (type u8 clocks class))
           (if (= (aref *pscn* i) 0)
               (if (= (aref *cph* i) class) 1 0)
               (if (= clocks 1)
                   (if (or (> (aref *plead* i) 0)
                           (= (aref *pbit* i) 0)
                           (= (aref *cph* i) class)) 1 0)
                   (if (or (> (aref *plead* i) 0) (> (aref *plag* i) 0))
                       1
                       (if (and (= clocks 2) (< (aref *pbit* i) 3)
                                (= (aref *pleft* i) clocks))
                           (if (= (mod (aref *pbit* i) 2) 1) 1 0)
                           (if (= (aref *cph* i) class) 1 0)))))))
        ((< i 4) (if (= (aref *cph* i) 1) 0 1))
        (t 1)))

(defun tia-merge-blocked (i)
  "T when a firing merge's second transfer is consumed by the player's bit-0 guard"
  (declare (type u8 i))
  (if (< i 2)
      (if (and (= (aref *pscn* i) 1) (= (aref *plead* i) 1) (= (aref *plag* i) 0)
               (= (aref *pleft* i) 1) (= (aref *pbit* i) 0))
          1 0)
      0))

;;; ---- the line's clock -----------------------------------------------------------------------------

(defun tia-line-start ()
  "a line starts: the clock at 0, a line counted for the frame's guard, the blank's
   end at its plain value, and the comb's latch released"
  (setq *hclk* 0 *hbrelease* +blank-end+ *mexta* 0)
  (a2600-line)
  nil)

(defun tia-rsync ()
  "RSYNC: the line's counter is grounded and the line restarts three colour clocks after
   the write, so the line ends where it stands with its undrawn pixels black [SPG RSYNC;
   VCSFACTS tia.md]"
  (setq *rsync-in* 3)
  nil)

(defun tia-rsync-restart ()
  "the RSYNC's restart: the line's undrawn pixels black, and the next line starts"
  (tia-line-stop)
  (tia-line-start)
  nil)

(defun tia-tick ()
  "one colour clock: the motion engine, the beam's pixel, the collisions, the
   objects' MOTCK edges, and the line's advance [TIAHWNOTES; VCSFACTS tia.md]"
  (let* ((pos *hclk*)
         (motck (if (>= (mod (+ pos 1) +line-clocks+) *hbrelease*) 1 0))
         (dark (if (>= pos *hbrelease*) 0 1)) (x (if (>= pos +blank-end+) (- pos +blank-end+) 0))
         (p0 0) (p1 0) (m0 0) (m1 0) (bl 0))
    (declare (type u16 pos x) (type u8 motck dark p0 p1 m0 m1 bl))
    (tia-write-apply)
    (tia-reset-apply)
    (tia-audio-tick)
    (tia-ext-decode)
    (dotimes (i 5)
      (declare (type u8 i))
      (setf (aref *merge* i) 0))
    (tia-move-step motck)
    (when (and (= dark 0) (= (mod pos 4) 0))
      (tia-pf-latch))
    (setq p0 (tia-player-output 0)
          p1 (tia-player-output 1)
          m0 (tia-missile-output 0)
          m1 (tia-missile-output 1)
          bl (tia-ball-output))
    (tia-picture-pairs x 0 p0 p1 m0 m1 bl dark)   ; which line it is makes no difference
    (when (and (>= pos +blank-end+) (< (tia-row) (win-height)))
      (tia-picture-dot x (tia-row) p0 p1 m0 m1 bl dark))
    (when (= motck 1)
      (dotimes (i 5)
        (declare (type u8 i))
        (if (= (aref *subsume* i) 1)
            (setf (aref *subsume* i) 0)
            (tia-obj-tick i))
        (when (and (= (aref *merge* i) 1)
                   (= (aref *mergef* i) 1)
                   (= (aref *mergeb* i) 0))
          (tia-obj-tick i)
          (setf (aref *subsume* i) 1))))
    (when (= pos 64)
      (setq *hbrelease* (if (= *mexta* 1) +blank-late+ +blank-end+)))
    (if (/= *rsync-in* 0)
        (progn (setq *rsync-in* (wrap 8 (- *rsync-in* 1)))
               (when (= *rsync-in* 0) (tia-rsync-restart)))
        (progn (setq *hclk* (+ pos 1))
               (when (= *hclk* +line-clocks+)
                 (tia-line-over +win-w+)
                 (tia-line-start))))
    (setq *cclk* (wrap 64 (+ *cclk* 1))))
  nil)

;;; ---- the input ports ------------------------------------------------------------------------------

;; an INPT0 to INPT3 read: the port is grounded while VBLANK D7 dumps it, and charges
;; through the paddle's pot when it does not; it reads 1 once the charge passes the input
;; threshold (SPG TIA 1A 8.B; SPG 12.1). The paddles' pot is 1 M-ohm and the port has a 68 nF
;; capacitor, so the time to the threshold is in proportion to the pot [FSM; 2K6SPECS
;; "Controllers: Paddles"], and its full scale is the 380 scanlines 2K6SPECS measured at one
;; end of the pot, 228 colour clocks a line. With no paddle connected nothing pulls the
;; port up and it reads 0 for ever (2K6SPECS's timeout advice; the model's ports have a
;; pot always, of the place the host pad gives).
(defconstant +paddle-full-cc+ #x15310)     ; 380 lines of 228 colour clocks

(defun inpt-port (i)
  "INPT I (0 to 3) as D7: 1 when the port's charge has passed the threshold"
  (declare (type u8 i))
  (if (= (vblank-bit 7) 1)
      0
      (let ((full (* (aref *paddle-pos* i) +paddle-full-cc+))
            (out 0))
        (declare (type u32 full) (type u8 out))
        (when (>= (wrap 64 (- *cclk* (aref *inpt-charge* i))) (floor full 255))
          (setq out 1))
        out)))

(defun inpt-fire (port)
  "INPT PORT (4 the left joystick's fire, 5 the right's) as D7: the latch while VBLANK D6
   enables it, the pin otherwise [SPG TIA 1A 8.C]"
  (declare (type u8 port))
  (if (= (vblank-bit 6) 1)
      (if (= port 4) *latch0* *latch1*)
      (if (= port 4) (aref *fire-pin* 0) (aref *fire-pin* 1))))

;;; ---- the reads -------------------------------------------------------------------------------------

;; each register drives only its lines, the collisions D7 and D6, the inputs D7, $0E and $0F none: the rest keep BUS,
;; the last byte on the data bus [VCSFACTS bus.md]. A4 to A6 are not decoded for a read
(defdevice tia-rd :size 16 :width 8 :with ((bus u8)) :rest bus)
(defdevreg tia-rd cx    (#x0 :count 8) :access :ro :read (logior (logand (aref *cx* i) #xC0) (logand bus #x3F)))
(defdevreg tia-rd inpt  (#x8 :count 4) :access :ro :read (logior (ash (inpt-port i) 7) (logand bus #x7F)))
(defdevreg tia-rd fire  (#xC :count 2) :access :ro :read (logior (ash (inpt-fire (+ 4 i)) 7) (logand bus #x7F)))
(define-device-access tia-rd)

(defun tia-read (a)
  "a TIA read: what the register drives over the bus's last byte, which it is from now on"
  (declare (type u16 a))
  (setq *residue* (tia-rd-read *residue* a))
  *residue*)

(defun tia-peek (a)
  "what a TIA read register drives, with no cycle and no effect: its bits on the lines it drives, nothing on the rest"
  (declare (type u16 a))
  (tia-rd-read 0 a))

;;; ---- the writes ------------------------------------------------------------------------------------

(defun tia-vsync-write (v)
  "VSYNC: D1 starts vertical sync and D1 0 ends it, and the frame ends with it"
  (declare (type u8 v))
  (let ((new (if (logtest v #x02) 1 0)))
    (declare (type u8 new))
    (when (and (= *vsync* 1) (= new 0))
      (tia-frame-stop)
      (frame-end))
    (setq *vsync* new))
  nil)

(defun tia-vblank-write (v old)
  "VBLANK's edges: D6 enables the INPT4 and INPT5 latches (and disabling it resets them to
   true), and D7 grounds INPT0 to INPT3, whose charge starts when the dump ends [SPG VBLANK].
   The register itself is stored by TIA-WRITE before this; OLD is its value before it"
  (declare (type u8 v old))
  (when (and (/= (logand old #x80) 0) (= (logand v #x80) 0))
    (dotimes (i 4) (setf (aref *inpt-charge* i) *cclk*)))
  (cond ((and (= (logand old #x40) 0) (/= (logand v #x40) 0))
         (tia-pins-update))                         ; enabled: a pin low clears its latch
        ((and (/= (logand old #x40) 0) (= (logand v #x40) 0))
         (setq *latch0* 1 *latch1* 1)))             ; disabled: the latches reset to true
  (tia-pins-update)
  nil)

(defun tia-reset-write (i)
  "a reset strobe for object I: its level grips the START decode from the write's bus cycle,
   and its release two clocks later kills an unshown gate and plants the counter. A wrap that
   ran on the bus cycle's first or second colour clock is taken back: its catch is not retimed
   and its START is not delivered. The ball has no such grip, because RESBL's write itself
   starts a fresh ball scan [VCSFACTS tia.md, section 12; MISSINGNO player.rs reset_rise, whose
   console.rs match lists no RESBL; the suite's collision/merge-delivery and resbl-kill]"
  (declare (type u8 i))
  (setf (aref *rpend* i) 2)
  (when (/= i 4) (setf (aref *chold* i) 1))
  ;; the strobe's decoded level rises at the write's bus cycle's first colour clock, two
  ;; before the write lands here, so a wrap that ran on the cycle's first or second clock
  ;; is taken back: its catch is not retimed and its START is not delivered [MISSINGNO
  ;; player.rs reset_rise, console.rs TIA_RESET_HC; the suite's collision/merge-delivery
  ;; leg 3, a stroke across the scan start]
  (let ((span (- *cclk* (aref *cwrap-clk* i))))
    (declare (type u64 span))
    (when (and (< i 4) (= (aref *cdeliv* i) 1) (<= span 2))
      (setf (aref *cpending* i) (aref *cpre* i))
      (cond ((< i 2)
             ;; the wrap's delivery replaced the scan that stood before it: that
             ;; one runs on, as the reference's suppressed wrap body leaves it
             (setf (aref *pscn* i) (aref *cscan* i) (aref *plead* i) (aref *cslead* i)
                   (aref *pbit* i) (aref *csbit* i) (aref *pleft* i) (aref *csleft* i)
                   (aref *plag* i) (aref *cslag* i)))
            (t (setf (aref *glead* i) 0 (aref *gleft* i) 0 (aref *guns* i) 0))))
    nil))

(defun tia-reset-apply ()
  "a reset strobe written on an earlier clock plants now, at this clock's start: its level
   holds the decode from the write until the release, one clock later"
  (dotimes (i 5)
    (declare (type u8 i))
    (when (> (aref *rpend* i) 0)
      (setf (aref *rpend* i) (- (aref *rpend* i) 1))
      (when (= (aref *rpend* i) 0)
        (cond ((< i 2)
               (tia-pc-plant i)
               (setf (aref *chold* i) 0))
              ((< i 4)
               (let ((leading (if (> (aref *glead* i) 0) 1 0)))
                 (declare (type u8 leading))
                 (tia-gate-kill i)
                 (tia-pc-plant i)
                 (setf (aref *chold* i) 0)
                 (when (= leading 1) (tia-pc-inject i))))
              (t
               (tia-gate-kill i)
               (tia-pc-plant i)
               (tia-pc-inject i))))))
  nil)

(defparameter *wreg* #xFF)            ; a write waiting for its commit: its register
(defparameter *wval* 0)               ; and the byte it drives
(defparameter *wdelay* 0)             ; and the clocks until the commit

(defun tia-write-later (r v clocks)
  "register R takes V at the commit CLOCKS clocks on (TIA-WRITE-APPLY)"
  (declare (type u8 r v clocks))
  (setq *wreg* r *wval* v *wdelay* clocks)
  nil)

;; when each register takes a write's byte: the commit is on a grid fixed to the register. The colour registers land on
;; the write's own clock, their latches transparent to the output mux, the playfield's two clocks later and the rest
;; one, and a strobe's plant one clock after its level rises [MISSINGNO]. A strobe acts on any write, its data ignored;
;; A0 to A5 name the register (mem.lisp gives no more), so each appears at $xx00 and $xx40 of its window [SPG 2.0]
(defdevice tia-grid :size 64 :width 8)
(defdevreg tia-grid vsync     #x00             :access :wo :keep 0 :write ((tia-write-commit off v)))
(defdevreg tia-grid vblank    #x01             :access :wo :keep 0 :write ((tia-write-later off v 2)))
;; WSYNC, RSYNC, NUSIZ0 and 1, the colours
(defdevreg tia-grid colours   (#x02 :count 8)  :access :wo :keep 0 :write ((tia-write-commit off v)))
;; CTRLPF, REFP0 and 1; PF0, PF1 and PF2
(defdevreg tia-grid control   (#x0A :count 3)  :access :wo :keep 0 :write ((tia-write-later off v 2)))
(defdevreg tia-grid playfield (#x0D :count 3)  :access :wo :keep 0 :write ((tia-write-later off v 3)))
;; RESP0, RESP1, RESM0, RESM1 and RESBL
(defdevreg tia-grid resets    (#x10 :count 5)  :access :wo :keep 0 :write ((tia-reset-write i)))
;; from AUDC0 to RESMP1
(defdevreg tia-grid objects   (#x15 :count 21) :access :wo :keep 0 :write ((tia-write-later off v 2)))
;; HMOVE's SEC latches on the strobe's rise
(defdevreg tia-grid hmove     #x2A             :access :wo :keep 0 :write ((tia-write-commit off v)))
;; HMCLR, CXCLR
(defdevreg tia-grid clears    (#x2B :count 2)  :access :wo :keep 0 :write ((tia-write-later off v 2)))
(define-device-access tia-grid)

(defun tia-write (r v)
  "the CPU's write of V to register R"
  (declare (type u8 r v))
  (tia-grid-write r v)
  (tia-picture-changed)
  nil)

(defun tia-write-apply ()
  "the write whose commit clock is now: its register takes the byte and its own edges run"
  (when (> *wdelay* 0)
    (setq *wdelay* (- *wdelay* 1))
    (when (= *wdelay* 0)
      (tia-write-commit *wreg* *wval*)
      (tia-picture-changed)))
  nil)

;; the 45 registers a write reaches, by their names [SPG 2.0]; what each does as it takes its byte
(defdevice tia-wr :size 64 :width 8)
(defdevreg tia-wr vsync  #x00 :place (aref *tia-r* #x00)
  :write ((tia-vsync-write v)))
(defdevreg tia-wr vblank #x01 :place (aref *tia-r* #x01)
  :write ((tia-vblank-write v old)))
;; RDY low until the line's colour clock 0 (mem.lisp releases it); written on clock 0, it holds nothing
(defdevreg tia-wr wsync  #x02 :place (aref *tia-r* #x02)
  :write ((unless (= *hclk* 0) (setq *wsync* 1) (setf (m6502-rdy *cpu*) 0))))
(defdevreg tia-wr rsync  #x03 :place (aref *tia-r* #x03)
  :write ((tia-rsync)))
(defdevreg tia-wr nusiz0 #x04 :place (aref *tia-r* #x04))
(defdevreg tia-wr nusiz1 #x05 :place (aref *tia-r* #x05))
(defdevreg tia-wr colup0 #x06 :place (aref *tia-r* #x06))
(defdevreg tia-wr colup1 #x07 :place (aref *tia-r* #x07))
(defdevreg tia-wr colupf #x08 :place (aref *tia-r* #x08))
(defdevreg tia-wr colubk #x09 :place (aref *tia-r* #x09))
(defdevreg tia-wr ctrlpf #x0A :place (aref *tia-r* #x0A))
(defdevreg tia-wr refp0  #x0B :place (aref *tia-r* #x0B))
(defdevreg tia-wr refp1  #x0C :place (aref *tia-r* #x0C))
(defdevreg tia-wr pf0    #x0D :place (aref *tia-r* #x0D))
(defdevreg tia-wr pf1    #x0E :place (aref *tia-r* #x0E))
(defdevreg tia-wr pf2    #x0F :place (aref *tia-r* #x0F))
(defdevreg tia-wr resp0  #x10 :place (aref *tia-r* #x10))
(defdevreg tia-wr resp1  #x11 :place (aref *tia-r* #x11))
(defdevreg tia-wr resm0  #x12 :place (aref *tia-r* #x12))
(defdevreg tia-wr resm1  #x13 :place (aref *tia-r* #x13))
(defdevreg tia-wr resbl  #x14 :place (aref *tia-r* #x14))
;; AUDC0, AUDC1, AUDF0, AUDF1, AUDV0, AUDV1
(defdevreg tia-wr aud    (#x15 :count 6) :place (aref *tia-r* (+ #x15 i))
  :write ((tia-audio-write (+ #x15 i) v)))
(defdevreg tia-wr grp0   #x1B :place (aref *tia-r* #x1B)
  :write ((setq *grp1o* (aref *tia-r* #x1C))))
(defdevreg tia-wr grp1   #x1C :place (aref *tia-r* #x1C)
  :write ((setq *grp0o* (aref *tia-r* #x1B) *enablo* (logand (ash (aref *tia-r* #x1F) -1) 1))))
(defdevreg tia-wr enam0  #x1D :place (aref *tia-r* #x1D))
(defdevreg tia-wr enam1  #x1E :place (aref *tia-r* #x1E))
(defdevreg tia-wr enabl  #x1F :place (aref *tia-r* #x1F))
;; HMP0, HMP1, HMM0, HMM1, HMBL
(defdevreg tia-wr hm     (#x20 :count 5) :place (aref *tia-r* (+ #x20 i))
  :write ((setf (aref *mhm* i) v)))
(defdevreg tia-wr vdelp0 #x25 :place (aref *tia-r* #x25))
(defdevreg tia-wr vdelp1 #x26 :place (aref *tia-r* #x26))
(defdevreg tia-wr vdelbl #x27 :place (aref *tia-r* #x27))
;; RESMP0, RESMP1: released as D1 falls
(defdevreg tia-wr resmp  (#x28 :count 2) :place (aref *tia-r* (+ #x28 i))
  :write ((when (and (= (logand old 2) 2) (= (logand v 2) 0))
            (tia-resmp-release i))))
(defdevreg tia-wr hmove  #x2A :place (aref *tia-r* #x2A)
  :write ((tia-hmove-strobe)))
(defdevreg tia-wr hmclr  #x2B :place (aref *tia-r* #x2B)
  :write ((dotimes (k 5)
            (setf (aref *mhm* k) 0))))
(defdevreg tia-wr cxclr  #x2C :place (aref *tia-r* #x2C)
  :write ((dotimes (k 8)
            (setf (aref *cx* k) 0))))
(define-device-access tia-wr :write tia-write-commit)

;;; ---- power on ---------------------------------------------------------------------------------------

(defun tia-power-on ()
  "the chip at the console's power on: no source gives the registers' or the counter's
   power-on values; they are zeroed here, the line starts at its colour clock 0, the input
   latches start disabled and at true, and the dumped ports' capacitors start discharged
   (choices, README.md)"
  (setq *hclk* 0 *hbrelease* +blank-end+ *cclk* 0 *vsync* 0 *wsync* 0 *latch0* 1 *latch1* 1)
  (setf (m6502-rdy *cpu*) 1)
  (setq *grp0o* 0 *grp1o* 0 *enablo* 0)
  (setq *marm* 0 *mjust* 0 *mrip* #xFF *mextp* #xFF *mexta* 0)
  (setq *wreg* #xFF *wval* 0 *wdelay* 0 *rsync-in* 0)
  (dotimes (i 45) (setf (aref *tia-r* i) 0))
  (dotimes (i 8) (setf (aref *cx* i) 0))
  (dotimes (i 3) (setf (aref *pf-lat* i) 0))
  (dotimes (i 5)
    (setf (aref *pcnt* i) 0 (aref *cph* i) 0 (aref *cpending* i) 0 (aref *chold* i) 0
          (aref *rpend* i) 0 (aref *cdeliv* i) 0 (aref *cpre* i) 0 (aref *cwrap-clk* i) 0
          (aref *cscan* i) 0 (aref *cslead* i) 0 (aref *csbit* i) 0
          (aref *csleft* i) 0 (aref *cslag* i) 0
          (aref *glead* i) 0 (aref *gleft* i) 0 (aref *guns* i) 0
          (aref *mmore* i) 0 (aref *mhm* i) 0 (aref *mhcap* i) 0
          (aref *subsume* i) 0 (aref *merge* i) 0
          (aref *mergef* i) 0 (aref *mergeb* i) 0))
  (dotimes (i 2)
    (setf (aref *pscn* i) 0 (aref *plead* i) 0 (aref *pbit* i) 0
          (aref *pleft* i) 0 (aref *plag* i) 0))
  (dotimes (i 4) (setf (aref *inpt-charge* i) 0))
  (tia-picture-changed)
  (tia-audio-power-on)
  (read-pads)
  nil)
