;;;; pixel.lisp - a pixel of the picture of the ZX Spectrum's ULA as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 320 x 240 dots: 256 x 192 of paper in a border of 32 dots at the sides and 24 lines above and below. The paper has a
;;;; bit a dot, whose lines are not in order, and a byte of colours for each cell of 8 x 8 dots: ink in bits 0 to 2, paper
;;;; in bits 3 to 5, BRIGHT in bit 6, FLASH in bit 7, which swaps ink and paper in half of the frames. A pixel is a
;;;; function of its place, the 16 KiB from 4000h, the border's colour and the flash's phase, in four steps: the bit's
;;;; byte, the cell's byte, the number of the colour, the colour.
;;;;
;;;; An instruction's word is its step's number. From the same bodies come the processor's code (SCREEN-STEP) and a
;;;; graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.zxula)

(defconstant +screen-width+ 320)
(defconstant +screen-height+ 240)
(defconstant +screen-bytes+ 6912 "the bitmap's 6144 bytes and the 768 of the cells' colours")
(defconstant +screen-steps+ 4 "the instructions of a picture's program")

(defstruct (screen (:conc-name screen-))
  (memory (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16384)))
  (x 0 :type u32) (y 0 :type u32) (border 0 :type u32) (flash 0 :type u32)
  (data 0 :type u32) (attr 0 :type u32) (index 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 16384 :width 8 :doc "the 16 KiB from 4000h, of which the chip reads the first 6912 bytes")
  (x :width 9 :storage 32) (y :width 8 :storage 32)
  (border :width 3 :storage 32 :doc "the border's colour")
  (flash :width 1 :storage 32 :doc "1: the cells with FLASH swap ink and paper")
  (data :width 8 :storage 32 :doc "the dot's byte of the bitmap") (attr :width 8 :storage 32 :doc "the cell's colours")
  (index :width 4 :storage 32 :doc "the colour's number: BRIGHT, then green, red and blue") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the ZX Spectrum's picture: a step's number")

(defun zx-flash (frames)
  "the flash's phase after FRAMES frames: 16 of each"
  (declare (type u64 frames))
  (wrap 32 (logand (ash frames -4) 1)))

(defmacro px () "the dot's column of the paper: 256 or more in the border" `(wrap 32 (- (reg x) 32)))
(defmacro py () "its line: 192 or more in the border" `(wrap 32 (- (reg y) 24)))

(definsn screen fetch "00000000" (:doc "the bitmap's byte: the line's bits 7, 6 above its bits 2 to 0, those above 5 to 3")
  (let ((col (ash (px) -3)) (line (py)))
    (set-reg data (reg memory (logand (logior (ash (logand line #xC0) 5) (ash (logand line #x07) 8)
                                              (ash (logand line #x38) 2) col)
                                      #x3FFF)))))

(definsn screen colours "00000001" (:doc "the cell's byte, 32 a row of cells from 5800h")
  (set-reg attr (reg memory (logand (+ #x1800 (* 32 (ash (py) -3)) (ash (px) -3)) #x3FFF))))

(definsn screen choose "00000010"
  (:doc "the number: the border's colour, never bright, or the cell's ink where the bit is set, the leftmost first, and its paper where not")
  (let* ((a (reg attr))
         (bit (logand (ash (reg data) (- (- 7 (logand (px) 7)))) 1))
         (swap (logand (ash a -7) (reg flash))))
    (set-reg index (if (and (< (px) 256) (< (py) 192))
                       (logior (ash (logand a #x40) -3)
                               (if (= (logxor bit swap) 1) (logand a 7) (logand (ash a -3) 7)))
                       (reg border)))))

(definsn screen colour "00000011" (:doc "the colour of the number: each of red, green and blue is D7h, FFh when bright, or 0")
  (let* ((n (reg index))
         (level (if (logbitp 3 n) #xFF #xD7)))
    (set-reg rgb (logior (if (logbitp 1 n) (ash level 16) 0)
                         (if (logbitp 2 n) (ash level 8) 0)
                         (if (logbitp 0 n) level 0)))))

(defun screen-insn (k)
  "instruction K of the program of a picture"
  (declare (type u32 k))
  k)

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "zxula: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
