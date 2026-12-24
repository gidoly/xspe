;;;; render.lisp - the 2C02's picture on this machine: what the chip (src/isa/ppu2c02) is given, the dot's run and the
;;;; screen's lines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the visible lines (0-239) and the pre-render line (*PRE-LINE*) the chip's actions run at the dots its
;;;; schedule names (src/isa/ppu2c02/schedule.lisp).  The screen keeps the palette entry with PPUMASK's greyscale
;;;; (AND $30) and its emphasis bits above it.
;;;;
;;;; $2004 reads during rendering give the OAM buffer the evaluation uses: $FF over dots 1-64, the byte last read
;;;; from OAM over 65-256, secondary OAM's over 257-320 ("PPU OAM", "OAM buffer").

(in-package :sys.nes)

;;; ---- what the chip is given ----------------------------------------------------------------------------------

(defun chip-read (a) (declare (type u16 a)) (ppu-mem-read a))
(defun chip-bus (a) (declare (type u16 a)) (ppu-bus a) nil)
(defun oam-read (a) (declare (type u8 a)) (mem-read 8 (+ +oam+ a)))
(defun oam2-read (i) (declare (type u8 i)) (mem-read 8 (+ +oam2+ (logand i 31))))
(defun oam2-write (i v) (declare (type u8 i v)) (mem-write 8 (+ +oam2+ (logand i 31)) v) nil)

;;; ---- the screen's lines --------------------------------------------------------------------------------------

(define-layer-rows nes-picture isa.ppu2c02:picture
  (:now 256 240)
  (pal i (mem-read 8 (+ +pal-ram+ (palette-index i))))
  (r i (if (= i 0) *ppu-mask* (emphasis)))
  (colours i (aref *rgb* i))
  (hit n (setq *flags-next* (logior *flags-next* (if (= n 0) #x40 0)))))

;; what a dot shows of the chip's bits is src/isa/ppu2c02/pixel.lisp
(defun show-dot (x line bg bgpal sp sppal front s0 back)
  (declare (type u16 x line) (type u8 bg bgpal sp sppal front s0 back))
  (when (= s0 1) (nes-picture-pairs x line bg bgpal sp sppal front s0 back))
  (nes-picture-dot x line bg bgpal sp sppal front s0 back)
  nil)

;;; ---- a dot ---------------------------------------------------------------------------------------------------

(defun ppu-render-dot (line dot)
  "the picture's work at LINE's DOT (a visible line or the pre-render one)"
  (declare (type u16 line dot))
  (let ((visible (< line 240)))
    (when (and visible (= dot 257)) (nes-picture-line line))
    (run-dot (if (rendering-p) (if visible +visible+ +pre-render+) (if visible +hidden+ 3)) line dot))
  nil)
