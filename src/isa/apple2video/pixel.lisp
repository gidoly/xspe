;;;; pixel.lisp - a pixel of the Apple II's picture as a program of instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; 280 x 192 dots out of main memory, 40 bytes a line. A line is of one of three kinds: text (40 characters of 7 x 8
;;;; dots), lo-res (40 blocks of two colours, one above the other) and hi-res (7 dots a byte, whose colour follows the
;;;; dot's column, the byte's bit 7 and whether a neighbour is lit too). Which one, SCREEN-KIND says from the soft
;;;; switches and the line: with MIXED, the lines from 160 are text. A pixel is a function of its place, the line's kind,
;;;; the page, the flash's phase and the memory, in three steps: the byte, the number of the colour, the colour.
;;;;
;;;; An instruction's word is its step's number above the kind. From the same bodies come the processor's code
;;;; (SCREEN-STEP) and a graphics chip's graph (DEFINE-PIXEL-NODES).

(in-package :isa.apple2video)

(defconstant +screen-width+ 280)
(defconstant +screen-height+ 192)
(defconstant +screen-steps+ 3 "the instructions of a picture's program")
(defconstant +text+ 0)
(defconstant +lores+ 1)
(defconstant +hires+ 2)

(defstruct (screen (:conc-name screen-))
  (memory (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (65536)))
  (chargen (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (palette (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (32)))
  (x 0 :type u32) (y 0 :type u32) (page 0 :type u32) (flash 0 :type u32)
  (data 0 :type u32) (index 0 :type u32) (rgb 0 :type u32))

(defregs screen
  (memory :count 65536 :width 8 :doc "what the processor addresses")
  (chargen :count 512 :width 8 :doc "the characters' dots, 8 rows each: SCREEN-GLYPH")
  (palette :count 32 :width 24 :storage 32 :doc "the colours by their numbers, #xRRGGBB: SCREEN-COLOUR")
  (x :width 9 :storage 32) (y :width 8 :storage 32)
  (page :width 1 :storage 32 :doc "1: the second page of text, lo-res and hi-res")
  (flash :width 1 :storage 32 :doc "1: the flashing characters are inverted")
  (data :width 8 :storage 32 :doc "the byte")
  (index :width 5 :storage 32 :doc "its colour's number: 0 to 15 lo-res's, 16 the green of text") (rgb :width 24 :storage 32))

(defisa screen :width 8 :word 8 :endian :big :state screen
  :doc "a pixel of the Apple II's picture: a step's number, then the line's kind")

(defun screen-kind (text mixed hires y)
  "the kind of line Y with the soft switches TEXT, MIXED and HIRES"
  (declare (type u32 text mixed hires y))
  (cond ((or (= text 1) (and (= mixed 1) (>= y 160))) +text+)
        ((= hires 1) +hires+)
        (t +lores+)))

(defun screen-phase (frames)
  "the flash's phase after FRAMES frames: 16 of each"
  (declare (type u64 frames))
  (wrap 32 (logand (ash frames -4) 1)))

(defmacro text-line (page y)
  "where the 40 bytes of line Y of text or lo-res begin: rows of 8 lines, in three thirds"
  `(let ((row (ash ,y -3)))
     (+ #x400 (ash ,page 10) (ash (logand row 7) 7) (* (ash row -3) 40))))
(defmacro hires-line (page y)
  "where the 40 bytes of line Y of hi-res begin"
  `(+ #x2000 (ash ,page 13) (ash (logand ,y 7) 10) (ash (logand (ash ,y -3) 7) 7) (* (ash ,y -6) 40)))

(defun screen-line-address (kind page y)
  "where the 40 bytes that line Y of the KIND reads begin"
  (declare (type u32 kind page y))
  (if (= kind +hires+) (hires-line page y) (text-line page y)))

;;; BY HAND (#3954): these glyphs are a stand-in typed here, not the machine's character ROM. Wanted: the ROM's file.
(defun screen-glyph (ch gy)
  "row GY (0..7) of character CH's 5x7 dots, bits 4..0 = left..right"
  (declare (type u32 ch gy))
  (let ((c (logand ch #x3F)))
    (declare (type u32 c))
    (cond
      ((or (= gy 7) (= c #x20)) 0)      ; blank row 7 and space
      ((= c #x01) (case gy (0 #x04) (1 #x0A) (2 #x11) (3 #x1F) (4 #x11) (5 #x11) (t #x11))) ; A
      ((= c #x08) (case gy (3 #x1F) (t #x11))) ; H
      ((= c #x09) (case gy ((0 6) #x0E) (t #x04))) ; I
      ((= c #x10) (case gy (0 #x1E) (1 #x11) (2 #x11) (3 #x1E) (t #x10))) ; P
      ((= c #x18) (case gy ((0 6) #x11) ((1 5) #x0A) ((2 4) #x04) (t #x04))) ; X
      ((= c #x23) (case gy ((1 5) #x1F) (t #x0A))) ; #
      ((= c #x2A) (case gy (3 #x1F) ((1 5) #x15) (t #x0E))) ; *
      ((and (>= c #x30) (<= c #x39)) (case gy ((0 6) #x0E) (t #x11))) ; 0..9 box
      (t (case gy ((0 6) #x1F) (t #x15)))))) ; generic visible glyph

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *screen-colours*
    '(#x000000 #xDD0033 #x000099 #xDD22DD #x007722 #x555555 #x2222FF #x66AAFF
      #x885500 #xFF6600 #xAAAAAA #xFF9988 #x11DD00 #xFFFF00 #x44FF99 #xFFFFFF #x00FF66)
    "lo-res's 16 colours, then the green of text"))

(defun screen-colour (i)
  "the colour number I, #xRRGGBB; 0 for the numbers that no step gives"
  (declare (type u32 i))
  (macrolet ((colours () `(case i ,@(loop for c in *screen-colours* for n from 0 collect (list n c)) (t 0)))) (colours)))

(defmacro col () "the byte's column: x / 7, exact below 512" `(ash (* (reg x) 9363) -16))
(defmacro dot () "the dot within the byte, 0 to 6" `(logand (- (reg x) (* 7 (col))) 7))

(definsn screen fetch-row "0000000 -" (:doc "a byte of text or lo-res")
  (set-reg data (reg memory (wrap 16 (+ (text-line (reg page) (reg y)) (col))))))
(definsn screen fetch-hires "00000010" (:doc "a byte of hi-res")
  (set-reg data (reg memory (wrap 16 (+ (hires-line (reg page) (reg y)) (col))))))

(definsn screen glyph "00000100"
  (:doc "text: the character's row, its leftmost dot the second of seven; below 40h inverse, below 80h flashing")
  (let* ((ch (reg data))
         (bits (reg chargen (logior (ash (logand ch #x3F) 3) (logand (reg y) 7))))
         (on (logand (ash (logand (ash bits 1) #x3E) (- (logand (- 6 (dot)) 7))) 1))
         (inv (if (< ch #x40) 1 (if (< ch #x80) (reg flash) 0))))
    (set-reg index (if (= (logxor on inv) 1) 16 0))))

(definsn screen blocks "00000101" (:doc "lo-res: the low four bits above, the high four below")
  (set-reg index (if (= (logand (reg y) 4) 0) (logand (reg data) 15) (ash (reg data) -4))))

(definsn screen artifacts "00000110"
  (:doc "hi-res: a lit dot with a lit neighbour in its byte is white; alone it is violet or green, or with bit 7 blue or orange, by its column")
  (let* ((d (reg data))
         (cur (logand (ash d (- (dot))) 1))
         (left (logand (ash (logand (ash d 1) #xFF) (- (dot))) 1))
         (right (logand (ash (logand d #x7F) (- (+ (dot) 1))) 1))
         (odd (logand (reg x) 1)))
    (set-reg index (if (= cur 0)
                       0
                       (if (= (logior left right) 1)
                           15
                           (if (= (logand d #x80) 0)
                               (if (= odd 1) 12 3)
                               (if (= odd 1) 9 6)))))))

(definsn screen colour "000010 --" (:doc "the colour of the number")
  (set-reg rgb (reg palette (reg index))))

(defun screen-insn (k kind)
  "instruction K of the program of a line of the KIND"
  (declare (type u32 k kind))
  (logior (ash k 2) (logand kind 3)))

(defun screen-illegal (cpu insn)
  (declare (type screen cpu) (type (unsigned-byte 8) insn) (ignore cpu))
  (host-write-string "apple2video: no instruction of a pixel has the word ") (host-write-hex insn 2) (host-newline)
  nil)
(define-executor screen-step screen :illegal screen-illegal)
