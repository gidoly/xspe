;;;; ppu.lisp - the NES's 2C02 PPU: its registers, its I/O latch, its memory, VBlank and the NMI, dot by dot.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [NESDEV] "PPU registers", "PPU scrolling", "PPU frame timing", "PPU
;;;; rendering", "PPU power up state", "Open bus behavior", "NMI". A frame is 262
;;;; lines of 341 dots on the NTSC 2C02 (312 on the PAL 2C07): 0-239 the
;;;; picture, 240 idle, 241-260 the vertical blank (241-310), 261 (311) the
;;;; pre-render line, *PRE-LINE*, whose last dot the 2C02's odd frames skip
;;;; while the background or the sprites are shown (the 2C07 skips none).
;;;; *PPU-LINE* and *PPU-DOT* are the dot the PPU makes next (PPU-DOT, at the
;;;; master clock mem.lisp gives).
;;;;
;;;; - VBlank: the flag is set at line 241's dot 1 and cleared, with sprite 0
;;;;   hit and the overflow, at the pre-render line's dot 1. A PPUSTATUS read latches the
;;;;   VBlank flag at its start but the sprite flags at its end, the CPU
;;;;   cycle's end here (the 2A03G's M2 is high 7.5 master clocks [ACCURACYCOIN
;;;;   "$2002 flag timing"]; mem.lisp's READ-CYCLE). The NMI output is the flag
;;;;   ANDed with PPUCTRL's bit 7 (*NMI-LINE*); the CPU samples it at the end of
;;;;   each of its cycles and takes a rising edge (mem.lisp), so an NMI enabled
;;;;   during the blank comes at once, and a PPUSTATUS read in the CPU cycle
;;;;   whose dots set the flag reads it set and the NMI never comes. A read the
;;;;   dot before the flag's set reads it clear, and the flag stays clear that
;;;;   frame, with no NMI [NESDEV "NMI", "PPU frame timing"].
;;;; - The registers' I/O latch: a write fills it; a read gives it where the
;;;;   register drives nothing (the write-only ones, PPUSTATUS's low 5 bits, a
;;;;   palette read's top 2 bits on the 2C02G) and fills what the register
;;;;   drives. A bit not refreshed with a 1 for 600 ms reads 0 ("Open bus
;;;;   behavior": "decays after ~600 ms"; 600 is a choice in that range).
;;;; - Until the pre-render line of the first frame after power on or reset,
;;;;   PPUCTRL, PPUMASK, PPUSCROLL and PPUADDR take no write ("PPU power up state").
;;;; - The PPU's memory: the pattern tables (the cartridge's), the nametables
;;;;   (the console's 2 KiB through the cartridge's wiring), the palette
;;;;   ($3F10, $3F14, $3F18, $3F1C are $3F00, $3F04, $3F08, $3F0C), read with
;;;;   its low 4 bits 0 in greyscale mode ("PPU palettes"; PPUMASK bit 0).

(in-package :sys.nes)

(defun latch-decay () "600 ms in master clocks" (if (= *tv* 2) 15961027 12885714))

(declaim (type u16 *ppu-line* *ppu-dot*)
         (type u8 *ppu-mask* *vbl* *s0hit* *ovf* *w* *rbuf* *latch*
              *nmi-line* *vbl-suppress* *ppu-ready* *ppu-odd*)
         (type (simple-array u64 (8)) *latch-at*))
(defparameter *ppu-line* 0)
(defparameter *ppu-dot* 0)
(defparameter *ppu-mask* 0)             ; PPUMASK
;; a PPUMASK write takes effect this many dots later: 2 to 5 by the PPU and the CPU/PPU clock alignment
;; [ACCURACYCOIN "BG Serial In"], 3 at the alignment this machine runs (Frozen OAM2 Increment passes at 3 alone)
(defconstant +mask-delay+ 3)
(declaim (type u8 *mask-next* *mask-in*))
(defparameter *mask-next* 0)            ; the value written, waiting
(defparameter *mask-in* 0)              ; the dots until it takes effect (0: none waits)
(defparameter *vbl* 0)                  ; PPUSTATUS bit 7
(defparameter *s0hit* 0)                ; bit 6
(defparameter *ovf* 0)                  ; bit 5
;; the chip's *FLAGS-NEXT*, the sprite flags a dot raised: PPUSTATUS shows them from the dot after [ACCURACYCOIN
;; "$2002 flag timing" 2: both a read later than the dot that makes them]
(defparameter *w* 0)                    ; the write toggle of PPUSCROLL and PPUADDR
(defparameter *rbuf* 0)                 ; PPUDATA's read buffer
(defparameter *latch* 0)                ; the registers' I/O latch
(defparameter *latch-at* (make-array 8 :element-type 'u64 :initial-element 0))   ; each bit's last refresh
(defparameter *nmi-line* 0)             ; VBlank AND PPUCTRL bit 7
(defparameter *vbl-suppress* 0)         ; 1: a PPUSTATUS read the dot before: no flag, no NMI this frame
(defparameter *ppu-ready* 0)            ; 0: after power on or reset, until the first pre-render line
(defparameter *ppu-odd* 0)              ; 1: an odd frame

(defun emphasis ()
  "PPUMASK's emphasis bits as the screen keeps them (red, green, blue): the 2C07 has red and green the other way
   round [NESDEV \"PPU registers\", \"Colour emphasis\"]"
  (let ((e (ash *ppu-mask* -5)))
    (declare (type u8 e))
    (if (= *tv* 2) (logior (logand e 4) (ash (logand e 1) 1) (ash (logand e 2) -1)) e)))

(defun rendering-p ()
  "the background or the sprites shown"
  (/= (logand *ppu-mask* #x18) 0))

(defun nmi-update ()
  "the NMI output again (the CPU samples it at its cycle's end: mem.lisp's CYCLE-END)"
  (setq *nmi-line* (if (and (= *vbl* 1) (logbitp 7 *ppu-ctrl*)) 1 0))
  nil)

;;; ---- the I/O latch ------------------------------------------------------------------------------------

(defun latch-read ()
  "the latch, its bits that decayed read (and kept) as 0"
  (dotimes (b 8)
    (when (and (logbitp b *latch*) (> (- *master* (aref *latch-at* b)) (latch-decay)))
      (setq *latch* (logand *latch* (logxor (ash 1 b) #xFF)))))
  *latch*)

(defun latch-fill (v mask)
  "the bits MASK selects of V into the latch, its 1s refreshed"
  (declare (type u8 v mask))
  (setq *latch* (logior (logand (latch-read) (logxor mask #xFF)) (logand v mask)))
  (dotimes (b 8)
    (when (and (logbitp b mask) (logbitp b v)) (setf (aref *latch-at* b) *master*)))
  nil)

;;; ---- the PPU's memory ---------------------------------------------------------------------------------

(defun palette-index (a)
  (declare (type u16 a))
  (let ((i (logand a #x1F)))
    (declare (type u8 i))
    (if (= (logand i #x13) #x10) (logand i #x0F) i)))

(defun ppu-mem-read (a)
  "the byte at the PPU's address A (14 bits), A on its address bus (the MMC3 watches A12: mapper.lisp)"
  (declare (type u16 a))
  (let ((a (logand a #x3FFF)))
    (declare (type u16 a))
    (ppu-bus a)
    (cond ((< a #x2000) (chr-read a))
          ((< a #x3F00) (mem-read 8 (+ +ciram+ (nametable-offset a))))
          (t (mem-read 8 (+ +pal-ram+ (palette-index a)))))))

(defun ppu-mem-write (a v)
  (declare (type u16 a) (type u8 v))
  (let ((a (logand a #x3FFF)))
    (declare (type u16 a))
    (ppu-bus a)
    (cond ((< a #x2000) (chr-write a v))
          ((< a #x3F00) (mem-write 8 (+ +ciram+ (nametable-offset a)) v))
          (t (mem-write 8 (+ +pal-ram+ (palette-index a)) (logand v #x3F))
             (nes-picture-changed))))
  nil)

(defun v-step ()
  "PPUDATA's access done: V on by 1 or 32 (PPUCTRL bit 2); during rendering, coarse X and Y on at once
   (\"PPU scrolling\", \"$2007 reads and writes\")"
  (if (and (rendering-p) (or (< *ppu-line* 240) (= *ppu-line* *pre-line*)))
      (progn (inc-coarse-x) (inc-y))
      (progn (setq *v* (logand (+ *v* (if (logbitp 2 *ppu-ctrl*) 32 1)) #x7FFF))
             (idle-bus)))
  nil)

(defun idle-bus ()
  "outside rendering the PPU's address bus holds V"
  (unless (and (rendering-p) (or (< *ppu-line* 240) (= *ppu-line* *pre-line*))) (ppu-bus (logand *v* #x3FFF)))
  nil)

;;; ---- the registers ------------------------------------------------------------------------------------

;; $2000-$2007. A write fills the I/O latch whatever the register takes (PPU-WRITE); a read gives the latch where no
;; register drives. A register that is not there until the pre-render line of the first frame (:when) takes no write.
(defdevice ppu-regs :size 256 :width 8 :rest (latch-read))
(defdevreg ppu-regs ppuctrl 0 :access :wo :place *ppu-ctrl* :when (= *ppu-ready* 1)
  :write ((setq *t* (logior (logand *t* #x73FF) (ash (logand v 3) 10)))
          (nmi-update)))
(defdevreg ppu-regs ppumask 1 :access :wo :place *mask-next* :when (= *ppu-ready* 1)
  :write ((setq *mask-in* +mask-delay+)))
(defdevreg ppu-regs ppustatus 2 :access :ro :read-acts t
  :read (let ((v (logior (ash *vbl* 7) (ash *s0hit* 6) (ash *ovf* 5) (logand (latch-read) #x1F))))
          (declare (type u8 v))
          (when (and (= *ppu-line* 241) (= *ppu-dot* 1)) (setq *vbl-suppress* 1))
          (setq *vbl* 0 *w* 0)
          (nmi-update)
          (latch-fill v #xE0)
          v))
(defdevreg ppu-regs oamaddr 3 :access :wo :place *oam-addr*)
(defdevreg ppu-regs oamdata 4 :keep 0 :read-acts t
  :read (let* ((v (if (and (rendering-p) (or (< *ppu-line* 240) (= *ppu-line* *pre-line*)))
                      *oam-buf*
                      (mem-read 8 (+ +oam+ *oam-addr*))))
               (v (if (= (logand *oam-addr* 3) 2) (logand v #xE3) v)))
          (declare (type u8 v))
          (latch-fill v #xFF)
          v)
  :write ((if (and (rendering-p) (or (< *ppu-line* 240) (= *ppu-line* *pre-line*)))
              ;; during rendering a write moves the address by 4 and writes nothing ("PPU OAM")
              (setq *oam-addr* (logand (+ *oam-addr* 4) #xFC))
              (progn (mem-write 8 (+ +oam+ *oam-addr*) v)
                     (setq *oam-addr* (logand (+ *oam-addr* 1) #xFF))))))
(defdevreg ppu-regs ppuscroll 5 :access :wo :keep 0 :when (= *ppu-ready* 1)
  :write ((if (= *w* 0)
              (setq *t* (logior (logand *t* #x7FE0) (ash v -3)) *fine-x* (logand v 7) *w* 1)
              (setq *t* (logior (logand *t* #x0C1F) (ash (logand v 7) 12) (ash (ash v -3) 5)) *w* 0))))
(defdevreg ppu-regs ppuaddr 6 :access :wo :keep 0 :when (= *ppu-ready* 1)
  :write ((if (= *w* 0)
              (setq *t* (logior (logand *t* #x00FF) (ash (logand v #x3F) 8)) *w* 1)
              (progn (setq *t* (logior (logand *t* #x7F00) v) *v* (logior (logand *t* #x7F00) v) *w* 0)
                     (idle-bus)))))
(defdevreg ppu-regs ppudata 7 :keep 0 :read-acts t
  :read (let ((a (logand *v* #x3FFF)))
          (declare (type u16 a))
          (if (>= a #x3F00)
              (let ((v (logior (logand (ppu-mem-read a) (if (logbitp 0 *ppu-mask*) #x30 #x3F))
                               (logand (latch-read) #xC0))))
                (declare (type u8 v))
                ;; the buffer takes the nametable byte under the palette
                (setq *rbuf* (ppu-mem-read (- a #x1000)))
                (v-step)
                (latch-fill v #x3F)
                v)
              (let ((v *rbuf*))
                (declare (type u8 v))
                (setq *rbuf* (ppu-mem-read a))
                (v-step)
                (latch-fill v #xFF)
                v)))
  :write ((ppu-mem-write *v* v)
          (v-step)))
(define-device-access ppu-regs :read ppu-read :write ppu-reg-write)

(defun ppu-write (r v)
  "a CPU write of V to register R"
  (declare (type u8 r v))
  (latch-fill v #xFF)
  (ppu-reg-write r v))

;;; ---- the dots -----------------------------------------------------------------------------------------

;; the picture's dots: render.lisp, loaded after this file
(declaim (notinline ppu-render-dot))

(defun ppu-dot ()
  "the PPU's next dot: VBlank's set and clear, the picture's work, then the dot after (an odd frame's skip)"
  (let ((line *ppu-line*) (dot *ppu-dot*))
    (declare (type u16 line dot))
    (when (and (> *mask-in* 0) (= (setq *mask-in* (- *mask-in* 1)) 0))
      (setq *ppu-mask* *mask-next*)
      (nes-picture-changed))
    (when (/= *flags-next* 0)
      (when (logbitp 6 *flags-next*) (setq *s0hit* 1))
      (when (logbitp 5 *flags-next*) (setq *ovf* 1))
      (setq *flags-next* 0))
    (when (= dot 1)
      (cond ((= line 241)
             (if (= *vbl-suppress* 1)
                 (setq *vbl-suppress* 0)
                 (setq *vbl* 1))
             (nmi-update)
             (frame-end))
            ((= line *pre-line*)
             (setq *vbl* 0 *s0hit* 0 *ovf* 0 *ppu-ready* 1)
             (nmi-update))
            (t nil)))
    (when (or (< line 240) (= line *pre-line*)) (ppu-render-dot line dot))
    ;; NTSC's odd frames skip the pre-render line's last dot; PAL's 2C07 skips none
    (cond ((and (= line *pre-line*) (= dot 339) (= *ppu-odd* 1) (= *tv* 1) (rendering-p))
           (setq *ppu-line* 0 *ppu-dot* 0 *ppu-odd* 0))
          ((< dot 340) (setq *ppu-dot* (+ dot 1)))
          ((< line *pre-line*) (setq *ppu-dot* 0 *ppu-line* (+ line 1)))
          (t (setq *ppu-dot* 0 *ppu-line* 0 *ppu-odd* (logxor *ppu-odd* 1)))))
  nil)

(defun ppu-power-on (reset)
  "the PPU at power on (RESET 0) or reset (1): PPUCTRL, PPUMASK, the toggle and the buffer cleared, the writes
   held until the first pre-render line; at power on also the flags, the addresses and the dot"
  (declare (type u8 reset))
  (setq *ppu-ctrl* 0 *ppu-mask* 0 *mask-in* 0 *flags-next* 0 *w* 0 *rbuf* 0 *ppu-ready* 0 *nmi-line* 0 *vbl-suppress* 0)
  (when (= reset 0)
    (setq *vbl* 0 *s0hit* 0 *ovf* 0 *oam-addr* 0 *oam2-addr* 0 *oam2-full* 0 *v* 0 *t* 0 *fine-x* 0 *latch* 0
          *ppu-line* 0 *ppu-dot* 0 *ppu-odd* 0)
    (dotimes (b 8) (setf (aref *latch-at* b) 0)))
  nil)
