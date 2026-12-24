;;;; color.lisp - the Game Boy Color on the Game Boy's area: its speed switch, banks, palette registers, HDMA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PANDOCS "CGB Registers", "Palettes", "VRAM Banks", "VRAM Tile Data", "LCDC.0", "Object Attributes",
;;;; "Drawing priority", "HDMA", "CPU speed switch"]. Loaded after src/sys/gb's files, this file defines again the
;;;; hooks they leave for the Color (io-read-more, io-write-more, gb-stop-insn, ppu-hblank, color-power-on);
;;;; the line with the Color's attributes and palettes is the Game Boy's own (src/sys/gb/ppu.lisp, by its model):
;;;;
;;;; - KEY1 ($FF4D): bit 0 asks for the speed switch, bit 7 reads the speed; STOP with bit 0 set switches it (and
;;;;   clears bit 0 and DIV) instead of stopping. In double speed an M-cycle is 2 dots (mem.lisp).
;;;; - VBK ($FF4F) picks VRAM's bank at $8000 (bit 0), SVBK ($FF70) work RAM's at $D000 (bits 0-2, 0 meaning 1).
;;;; - BCPS/BCPD ($FF68/$FF69) and OCPS/OCPD ($FF6A/$FF6B): 64 bytes of colours each, eight palettes of four
;;;;   RGB555 colours, the index's bit 7 moving it on after each data write; mode 3 hides them (reads $FF, writes
;;;;   lost).
;;;; - OPRI ($FF6C) bit 0: 0 objects by OAM order (the Color's), 1 by X (the Game Boy's).
;;;; - HDMA1-HDMA5 ($FF51-$FF55): a copy of 16-byte blocks from the source (its low 4 bits 0) to VRAM ($8000 +
;;;;   the destination's 13 bits, low 4 0). A write to HDMA5 with bit 7 clear copies its blocks (bits 0-6, + 1)
;;;;   at once, the CPU held 8 M-cycles a block (16 in double speed); with bit 7 set one block at each HBlank
;;;;   with the LCD on, 8 M-cycles held each; bit 7 clear while that runs stops it. HDMA5 reads the blocks left
;;;;   less 1, bit 7 set when none runs.
;;;; - The line in the Color's mode: each map entry's attributes in bank 1 (palette, bits 0-2; the tile's bank,
;;;;   3; X flip, 5; Y flip, 6; over objects, 7); an object's palette in bits 0-2 and its tile's bank in bit 3;
;;;;   LCDC bit 0 clear puts every object over the background and the window; an opaque background pixel
;;;;   (colour 1-3) shows over an object when its own bit 7 or the object's is set. In the Game Boy's mode (a
;;;;   cartridge whose header has no Color flag) the line is the Game Boy's, its shades through background
;;;;   palette 0 and object palettes 0 and 1, which the boot ROM fills from its table of games; without one,
;;;;   they are set to white, two greys and black ($7FFF $5294 $294A $0000), a choice.
;;;;
;;;; The screen holds RGB555 colours (present.lisp converts each 5-bit component as (c << 3) | (c >> 2)).
(in-package :sys.gb)

(declaim (type u8 *hdma-left* *hdma-on*))
(defparameter *hdma-left* 0)            ; HBlank DMA: the blocks left less 1; 0 until power on sets #x7F
(defparameter *hdma-on* 0)              ; 1: an HBlank DMA runs

;;; ---- the registers ------------------------------------------------------------------------------------
;; Offsets in the $FF00 page. Most are the Color's alone: in the Game Boy's mode nothing is there.

(defun cgb-pal-put (pal index v)
  "V into palette memory PAL at INDEX (BCPS or OCPS), which mode 3 loses -> the index after it"
  (declare (type (simple-array u8 (64)) pal) (type u8 index v))
  (unless (vram-blocked-p) (setf (aref pal (logand index 63)) v) (palettes-changed))
  (if (logbitp 7 index) (logior #x80 (logand (+ index 1) 63)) index))

(defdevice cgb :size #x100 :width 8 :rest #xFF)
;; bit 7 the speed (*DOUBLE*)
(defdevreg cgb key1 #x4D :var *key1* :reset 0 :keep #x01 :when (= *cgb* 1)
  :read (logior (ash *double* 7) #x7E (logand *key1* 1)))
(defdevreg cgb vbk #x4F :place *vbk* :keep #x01 :ones #xFE :when (= *cgb* 1))
(defdevreg cgb hdma1 #x51 :var *hdma-src-hi* :reset 0 :access :wo :when (= *cgb* 1))
(defdevreg cgb hdma2 #x52 :var *hdma-src-lo* :reset 0 :keep #xF0 :access :wo :when (= *cgb* 1))
(defdevreg cgb hdma3 #x53 :var *hdma-dst-hi* :reset 0 :keep #x1F :access :wo :when (= *cgb* 1))
(defdevreg cgb hdma4 #x54 :var *hdma-dst-lo* :reset 0 :keep #xF0 :access :wo :when (= *cgb* 1))
(defdevreg cgb hdma5 #x55 :keep 0 :when (= *cgb* 1)
  :read (logior (if (= *hdma-on* 1) 0 #x80) (logand *hdma-left* #x7F))
  :write ((hdma-write v)))
(defdevreg cgb bcps #x68 :var *bcps* :reset 0 :keep #xBF :ones #x40 :when (= *cgb* 1))
(defdevreg cgb bcpd #x69 :keep 0 :when (= *cgb* 1)
  :read (if (vram-blocked-p) #xFF (aref *bg-pal* (logand *bcps* 63)))
  :write ((setq *bcps* (cgb-pal-put *bg-pal* *bcps* v))))
(defdevreg cgb ocps #x6A :var *ocps* :reset 0 :keep #xBF :ones #x40 :when (= *cgb* 1))
(defdevreg cgb ocpd #x6B :keep 0 :when (= *cgb* 1)
  :read (if (vram-blocked-p) #xFF (aref *obj-pal* (logand *ocps* 63)))
  :write ((setq *ocps* (cgb-pal-put *obj-pal* *ocps* v))))
(defdevreg cgb opri #x6C :place *opri* :keep #x01 :ones #xFE :when (= *cgb* 1))
;; 0 means bank 1
(defdevreg cgb svbk #x70 :place *svbk* :keep #x07 :ones #xF8 :when (= *cgb* 1)
  :write ((when (= *svbk* 0) (setq *svbk* 1))))
;; $FF72-$FF75 only keep what is written; all but $FF74 in either mode
(defdevreg cgb ff72 #x72 :var *ff72* :reset 0)
(defdevreg cgb ff73 #x73 :var *ff73* :reset 0)
(defdevreg cgb ff74 #x74 :var *ff74* :reset 0 :when (= *cgb* 1))
(defdevreg cgb ff75 #x75 :var *ff75* :reset 0 :keep #x70 :ones #x8F)
(define-device-access cgb)

(defun io-read-more (a)
  "the Color's registers ($FF4C-$FF7F); in the Game Boy's mode only those its hardware keeps"
  (declare (type u16 a))
  (cgb-read (logand a #xFF)))

(defun io-write-more (a v)
  (declare (type u16 a) (type u8 v))
  (cgb-write (logand a #xFF) v)
  nil)

(defun color-power-on ()
  "the Color's registers at power on; in the Game Boy's mode the compatibility palettes (a choice: no boot ROM
   table of games)"
  (cgb-registers-reset)
  (setq *opri* (if (= *cgb* 1) 0 1) *hdma-left* #x7F *hdma-on* 0)
  (dotimes (i 64) (setf (aref *bg-pal* i) #xFF (aref *obj-pal* i) #xFF))
  (when (= *cgb* 0)
    (dotimes (p 3)
      (dotimes (k 4)
        (let ((c (case k (0 #x7FFF) (1 #x5294) (2 #x294A) (t 0))))
          (declare (type u16 c))
          (if (= p 0)
              (setf (aref *bg-pal* (* 2 k)) (logand c #xFF) (aref *bg-pal* (+ (* 2 k) 1)) (ash c -8))
              (setf (aref *obj-pal* (+ (* 8 (- p 1)) (* 2 k))) (logand c #xFF)
                    (aref *obj-pal* (+ (* 8 (- p 1)) (* 2 k) 1)) (ash c -8)))))))
  (palettes-changed))

;;; ---- HDMA --------------------------------------------------------------------------------------------

(defun hdma-block ()
  "one 16-byte block from the source to VRAM, both moved on, the CPU held 8 M-cycles (16 in double speed)"
  (let ((src (logior (ash *hdma-src-hi* 8) *hdma-src-lo*))
        (dst (logior (ash *hdma-dst-hi* 8) *hdma-dst-lo*)))
    (declare (type u16 src dst))
    (dotimes (k 16)
      (mem-write 8 (+ +vram+ (* *vbk* #x2000) (logand (+ dst k) #x1FFF)) (gb-peek8 (logand (+ src k) #xFFFF)))
      (mark-picture-page *gb-vram-marks* 512 (+ (* *vbk* #x2000) (logand (+ dst k) #x1FFF))))
    (let ((s (logand (+ src 16) #xFFFF)) (d (logand (+ dst 16) #x1FFF)))
      (declare (type u16 s d))
      (setq *hdma-src-hi* (ash s -8) *hdma-src-lo* (logand s #xFF) *hdma-dst-hi* (ash d -8) *hdma-dst-lo* (logand d #xFF))))
  (dotimes (k (if (= *double* 1) 16 8)) (gb-mcycle))
  nil)

(defun hdma-write (v)
  "HDMA5: a general copy at once (bit 7 clear), an HBlank one (set), or the HBlank one stopped"
  (declare (type u8 v))
  (cond ((and (= *hdma-on* 1) (not (logbitp 7 v)))
         (setq *hdma-on* 0 *hdma-left* (logand v #x7F)))
        ((logbitp 7 v)
         (setq *hdma-on* 1 *hdma-left* (logand v #x7F)))
        (t
         (dotimes (k (+ (logand v #x7F) 1)) (hdma-block))
         (setq *hdma-left* #x7F)))
  nil)

(defun ppu-hblank ()
  "an HBlank with the LCD on: the HBlank DMA's next block"
  (when (= *hdma-on* 1)
    (hdma-block)
    (if (= *hdma-left* 0)
        (setq *hdma-on* 0 *hdma-left* #x7F)
        (setq *hdma-left* (- *hdma-left* 1))))
  nil)

;;; ---- the speed switch -------------------------------------------------------------------------------

(defun gb-stop-insn (cpu)
  "STOP: with KEY1's bit 0 set in the Color's mode, the speed switched, the bit and DIV cleared; else the Game
   Boy's STOP"
  (declare (type gbsm83 cpu))
  (if (and (= *cgb* 1) (= (logand *key1* 1) 1))
      (progn (div-write) (setq *double* (logxor *double* 1) *key1* 0))
      (progn (div-write) (setf (gbsm83-halt cpu) 1) (setq *stopped* 1)))
  nil)
